defmodule Core.LIFG.RelationalFeedback do
  @moduledoc """
  Wire one evidence-gated ATL -> LIFG feedback pass into Core.

  Same-POS relational reweighting and independently replayed, full-span
  structural POS correction use only original scored candidates. Canonical
  word choices are updated together and ATL is rebuilt immediately. One
  bounded repair pass; no recursive learning or writes to BrainCells.
  """

  alias Brain.LIFG.RelationalFeedback, as: LIFG
  alias Core.Pipeline.Trace

  @spec attach(map(), keyword()) :: map()
  def attach(si, opts \\ [])

  def attach(%{} = si, opts) when is_list(opts) do
    report = LIFG.evaluate(si, opts)
    apply? = Keyword.get(opts, :apply?, true)

    structural =
      if Keyword.get(opts, :structural_pos?, true) and structural_conflict?(si) do
        replayed = Core.Syntax.RoleCompetition.attach(si)
        LIFG.structural_decisions(si, Map.get(replayed, :role_competition))
      else
        []
      end

    signatures = List.wrap(Map.get(si, :sentence_signatures))
    replayed = if signatures != [] and length(signatures) <= 64 and
        Keyword.get(opts, :conceptual?, true),
      do: Core.Syntax.Signatures.detect(si), else: []
    conceptual = LIFG.conceptual(si, replayed, opts)
    # Replay role support only where the new finite-clause pass can operate.
    predicate_roles =
      if Keyword.get(opts, :predicate_competition?, true) and
           Enum.any?(replayed, &match?(%{id: :finite_pp_clause}, &1)) do
        si |> Map.put(:sentence_signatures, replayed)
        |> Core.Syntax.RoleCompetition.attach() |> Map.get(:role_competition)
      end
    predicate = LIFG.predicate_conceptual(si, replayed, predicate_roles, opts)

    report =
      report
      |> Map.put(:conceptual_competition, conceptual)
      |> Map.put(:predicate_competition, predicate)
      |> Map.put(:predicate_morphology, Brain.LIFG.ContextFit.predicate_morphology(si))
      |> Map.put(:predicate_morphology_audit, Brain.LIFG.ContextFit.predicate_morphology_audit(si))
      |> Map.put(:structural_decisions, structural)
      |> Map.put(:structural_recommended_changes, Enum.count(structural, & &1.revision?))

    revisions =
      if apply? do
        priority = structural |> Enum.filter(&(&1.revision? == true))
          |> Enum.filter(&can_revise?(si, &1)) |> Enum.uniq_by(& &1.token_index) |> Enum.take(4)
        reserved = MapSet.new(Enum.map(priority, & &1.token_index))
        {joint, protected} =
          (conceptual.edges ++ predicate.edges)
          |> Enum.reduce({[], reserved}, fn edge, {accepted, protected} ->
            proposals = edge.decisions
            indices = case edge do
              %{modifier: modifier, head: head} -> MapSet.new([modifier, head])
              %{subject: subject, predicate: predicate_index} -> MapSet.new([subject, predicate_index])
            end
            cond do
              proposals != [] and MapSet.disjoint?(indices, protected) and
                  length(priority) + length(accepted) + length(proposals) <= 4 and
                  Enum.all?(proposals, &can_revise?(si, &1)) ->
                {accepted ++ proposals, MapSet.union(protected, indices)}
              is_map(Map.get(edge, :conceptual_cohort)) ->
                {accepted, MapSet.union(protected, indices)}
              true ->
                {accepted, protected}
            end
          end)
        remaining = report.decisions
          |> Enum.filter(&(&1.revision? == true and not MapSet.member?(protected, &1.token_index)))
          |> Enum.filter(&can_revise?(si, &1))
          |> Enum.uniq_by(& &1.token_index)
          |> Enum.take(4 - length(priority) - length(joint))
        priority ++ joint ++ remaining
      else
        []
      end

    {out, applied} =
      if revisions == [] do
        {si, []}
      else
        proposed =
          si
          |> Map.update!(:lifg_choices, &revise_choices(&1, revisions, si))
          |> Map.update!(:semantic_choices, &revise_choices(&1, revisions, si))

        # Validate the pure ATL projection *before* mutating the live region.
        if preflight_consistent?(proposed, revisions) do
          rebuilt =
            proposed
            |> Core.Brain.ATL.ingest([])
            |> Core.Brain.ATL.attach_lifg_pairs([])

          if atl_consistent?(rebuilt, revisions),
            do: {rebuilt, revisions},
            else: {si, []}
        else
          {si, []}
        end
      end

    result =
      report
      |> Map.put(:revisions_rejected, length(revisions) - length(applied))
      |> Map.put(:applied_revisions, Enum.map(applied, fn change ->
        %{token_index: change.token_index,
          from: change.selected_id,
          to: change.proposed_id,
          reason: Map.get(change, :reason, :atl_relation_dictionary_context)}
      end))
      |> Map.put(:applied?, applied != [])
      |> Map.put(:mode, if(apply?, do: :bounded_reanalysis, else: :observe_only))

    Core.Telemetry.emit([:core, :lifg, :conceptual_competition],
      %{pairs: Map.get(conceptual, :pairs_evaluated, 0), revisions: length(applied)},
      %{status: conceptual.status, factual_authority?: false,
        morphology: Map.get(result, :predicate_morphology),
        morphology_audit: Map.get(result, :predicate_morphology_audit),
        predicate_competition: %{status: predicate.status, pairs: predicate.pairs_evaluated,
          edges: Enum.map(predicate.edges, &Map.take(&1, [:subject, :predicate, :span, :status,
            :uncertainty, :pair_count, :joint_gap, :positive_pairs, :preferred_pair]))},
        signature_hypotheses: length(get_in(conceptual, [:signature_filter, :hypotheses]) || []),
        edges: Enum.map(conceptual.edges, fn edge ->
          compact = Map.take(edge, [:modifier, :head, :span, :status, :pair_count, :joint_gap])
          case Map.get(edge, :conceptual_cohort) do
            %{} = cohort -> Map.put(compact, :conceptual_cohort, Map.drop(cohort, [:witness_pairs]))
            _ -> compact
          end
        end)})

    out
    |> Map.put(:lifg_feedback, result)
    |> Trace.append(:lifg_relational_feedback,
      decision: if(applied == [], do: :preserved, else: :revised),
      reason: :atl_structural_context_for_lifg,
      meta: result)
  end

  def attach(si, _), do: si

  defp preflight_consistent?(si, revisions) do
    if Code.ensure_loaded?(Brain.ATL) and
         function_exported?(Brain.ATL, :reduce, 3) do
      slate =
        Brain.ATL.reduce(
          Map.get(si, :semantic_choices) || [],
          Map.get(si, :tokens) || [],
          Map.get(si, :sentence_signatures) || []
        )

      atl_consistent?(Map.put(si, :atl_slate, slate), revisions)
    else
      false
    end
  end

  defp atl_consistent?(si, revisions) do
    winners =
      si
      |> Map.get(:atl_slate, %{})
      |> case do
        %{winners: list} when is_list(list) -> list
        _ -> []
      end

    Enum.all?(revisions, fn %{token_index: index, proposed_id: id} = change ->
      required = Map.put(Map.get(change, :pair_witness_ids, %{}), index, id)
      Enum.all?(required, fn {slot, expected} ->
        Enum.any?(winners, fn winner ->
          Map.get(winner, :token_index) == slot and Map.get(winner, :id) == expected
        end)
      end)
    end)
  end

  defp structural_conflict?(si) do
    case Map.get(si, :role_competition) do
      %{source: :core_syntax_and_attested_dictionary_pos, roles: roles} when is_map(roles) ->
        Enum.any?(List.wrap(Map.get(si, :lifg_choices)), fn choice ->
          case Map.get(roles, Map.get(choice, :token_index)) do
            %{status: :supported, pos: pos} ->
              pos_of(Map.get(choice, :id)) not in [nil, pos]
            _ -> false
          end
        end)
      _ -> false
    end
  end

  defp can_revise?(si, decision) do
    index = decision.token_index
    old = decision.selected_id
    new = decision.proposed_id
    semantic = Map.get(si, :semantic_choices, []) |> List.wrap()
    lexical = Map.get(si, :lifg_choices, []) |> List.wrap()

    Enum.any?(semantic, fn c ->
      Map.get(c, :token_index) == index and Map.get(c, :id) == old and
        Map.get(c, :kind) != :mwe
    end) and
      Enum.any?(lexical, fn c ->
        Map.get(c, :token_index) == index and Map.get(c, :id) == old
      end) and
      is_map(candidate_for(si, index, new)) and
      (pos_of(old) == pos_of(new) or
        (Map.get(decision, :kind) == :structural_pos_revision and
          pos_of(new) == decision.role_evidence.pos)) and old != new
  end

  defp revise_choices(choices, revisions, si) do
    Enum.map(choices, fn choice ->
      case Enum.find(revisions, &(&1.token_index == Map.get(choice, :token_index) and
          &1.selected_id == Map.get(choice, :id))) do
        nil -> choice
        decision ->
          candidate = candidate_for(si, decision.token_index, decision.proposed_id)
          [first, second | _] =
            decision.posterior
            |> Map.values()
            |> Enum.sort(:desc)

          structural? = Map.get(decision, :kind) == :structural_pos_revision
          conceptual? = Map.get(decision, :kind) == :conceptual_pair_revision
          margin = if structural? or conceptual?, do: 0.0, else: max(first - second, 0.0)

          choice
          |> then(fn revised ->
            if structural? do
              revised
              |> Map.put(:pos, pos_of(decision.proposed_id))
              |> Map.put(:lemma, get(candidate, :lemma) || get(candidate, :norm) ||
                hd(String.split(decision.proposed_id, "|", parts: 2)))
              |> Map.put(:alt_ids, Map.keys(decision.posterior) -- [decision.proposed_id])
              |> Map.put(:structural_revision, %{from: decision.selected_id,
                role: decision.role_evidence, probability_kind: :unchanged_lexical_prior,
                exact_sense_verified?: false})
              |> Map.drop([:semantic_control, :usage_register, :spatial_pp,
                :sense_focus, :definition_context_evidence])
            else
              if conceptual? do
                revised
                |> Map.put(:conceptual_revision, %{from: decision.selected_id,
                  pair_indices: decision.pair_indices, joint_score: decision.joint_score,
                  probability_kind: :unchanged_lexical_prior, exact_sense_verified?: false})
                |> Map.put(:alt_ids, Map.keys(decision.posterior) -- [decision.proposed_id])
                |> Map.drop([:semantic_control, :usage_register, :spatial_pp,
                  :sense_focus, :definition_context_evidence])
              else
                revised
              end
            end
          end)
          |> Map.put(:id, decision.proposed_id)
          |> then(fn revised ->
            if Map.has_key?(revised, :chosen_id) do
              Map.put(revised, :chosen_id, decision.proposed_id)
            else
              revised
            end
          end)
          |> Map.put(:score, Map.get(decision.posterior, decision.proposed_id))
          |> Map.put(:candidate_probs, decision.posterior)
          |> Map.put(:margin, margin)
          |> Map.put(:relational_feedback_uncertain?, margin < 0.15)
          |> Map.put(:definition, get(candidate, :definition))
          |> Map.put(:example, get(candidate, :example))
          |> Map.put(:source, get(candidate, :source) || Map.get(choice, :source))
          |> Map.put(:relational_revision_from, decision.selected_id)
      end
    end)
  end

  defp candidate_for(si, index, id) do
    buckets = Map.get(si, :sense_candidates) || %{}
    (Map.get(buckets, index) || Map.get(buckets, Integer.to_string(index)) || [])
    |> List.wrap()
    |> Enum.find(&(get(&1, :id) == id))
  end

  defp pos_of(id) when is_binary(id) do
    case String.split(id, "|", parts: 3) do
      [_, pos, _] -> pos
      _ -> nil
    end
  end

  defp pos_of(_), do: nil

  defp get(map, key)
  defp get(%{} = map, key),
    do: Map.get(map, key, Map.get(map, Atom.to_string(key)))
  defp get(_, _), do: nil
end
