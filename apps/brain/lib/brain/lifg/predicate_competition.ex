defmodule Brain.LIFG.PredicateCompetition do
  @moduledoc """
  P-060: one uncertainty-directed subject/predicate candidate-pair pass.

  A replayed complete finite PP clause, independent supported roles, and
  matching original-word ATL/canonical choices are prerequisites. All scored
  eligible noun/verb candidates compete; the chosen predicate is NOT treated
  as semantic evidence. Each attested form-of root is an alternative cue.
  A literal definition overlap is positive but not proof of agent capability.
  Missing evidence remains neutral. No deletion, learning or WM admission.
  """
  alias Brain.LIFG.{CompetitionMetrics, ContextFit, SignatureFilter}
  alias Brain.Utils.Safe

  @max_original 256
  @max_senses 64
  @max_pairs 4096
  @lambda 0.45
  @min_gap 0.05
  @entropy_trigger 0.95
  @relative_trigger 0.10

  def evaluate(si, signatures, replayed_roles, opts \\ []) do
    base = %{status: :evaluated, source: :replayed_finite_predicate_dictionary_root_overlap,
      relation: :subject_predicate, pairs_evaluated: 0, edges: [], decisions: [],
      pair_budget: @max_pairs, lambda: @lambda, min_joint_gap: @min_gap,
      entropy_trigger: @entropy_trigger, relative_margin_trigger: @relative_trigger,
      factual_authority?: false, exact_sense_verified?: false}

    cond do
      not Keyword.get(opts, :conceptual?, true) or
          not Keyword.get(opts, :predicate_competition?, true) -> %{base | status: :disabled}
      not is_map(si) or not is_list(signatures) or length(signatures) > 64 ->
        %{base | status: :signature_budget_or_missing_evidence}
      true ->
        case edges(si, signatures, replayed_roles) do
          [edge] ->
            report = evaluate_edge(si, edge)
            %{base | edges: [report], status: report.status,
              pairs_evaluated: Map.get(report, :pair_count, 0), decisions: report.decisions}
          [] -> %{base | status: :no_replayed_subject_predicate_edge}
          _ -> %{base | status: :competing_complete_clauses}
        end
    end
  end

  defp edges(si, signatures, fresh_roles) do
    original = List.wrap(Map.get(si, :sentence_signatures))
    tokens = List.wrap(Map.get(si, :tokens)) |> Enum.filter(&(Map.get(&1, :n, 1) == 1))
    roles = role_map(Map.get(si, :role_competition))
    fresh = role_map(fresh_roles)

    if length(tokens) in 4..8 and length(original) <= 64 do
      last = length(tokens) - 1
      indices = Enum.map(tokens, &Map.get(&1, :index))
      if indices == Enum.to_list(0..last) do
        signatures
        |> Enum.flat_map(fn
          %{id: :finite_pp_clause, source: :core_syntax, span: {0, ^last},
            roles: %{subject_head: subject, predicate: predicate},
            evidence: evidence} = sig
          when is_integer(subject) and is_integer(predicate) and is_list(evidence) ->
            if predicate == subject + 1 and sig in original and
                 Enum.all?([:complete_finite_pp_clause, :dictionary_pos_witness,
                   :attested_finite_morphology, :original_contiguous_surface], &(&1 in evidence)) and
                 compatible_role?(roles, fresh, subject, "noun", :subject_head, sig.span) and
                 compatible_role?(roles, fresh, predicate, "verb", :predicate, sig.span) do
              [%{subject: subject, predicate: predicate, span: sig.span}]
            else
              []
            end
          _ -> []
        end)
        |> Enum.uniq()
      else
        []
      end
    else
      []
    end
  end

  defp role_map(%{source: :core_syntax_and_attested_dictionary_pos, roles: roles})
       when is_map(roles), do: roles
  defp role_map(_), do: %{}

  defp compatible_role?(roles, fresh, index, pos, kind, {first, last}) do
    case Map.get(roles, index) do
      %{status: :supported, pos: ^pos, role: ^kind, span: {a, b}, evidence: evidence} = role
      when is_integer(a) and is_integer(b) and is_list(evidence) ->
        role == Map.get(fresh, index) and first <= a and a <= index and
          index <= b and b <= last and :dictionary_pos_witness in evidence
      _ -> false
    end
  end

  defp evaluate_edge(si, edge) do
    base = Map.merge(edge, %{decisions: [], factual_authority?: false, exact_sense_verified?: false})
    with {:ok, subject} <- slate(si, edge.subject, "noun"),
         {:ok, predicate} <- slate(si, edge.predicate, "verb") do
      trigger = %{subject: uncertainty(subject.choice), predicate: uncertainty(predicate.choice)}
      base = Map.put(base, :uncertainty, trigger)
      count = length(subject.rows) * length(predicate.rows)
      cond do
        not trigger.subject.requested? and not trigger.predicate.requested? ->
          Map.put(base, :status, :not_uncertainty_targeted)
        count > @max_pairs -> Map.put(base, :status, :pair_budget_exceeded)
        true ->
          # The legacy scalar cue may already have influenced Stage1. The
          # new joint pass is diagnostic in that case, not a second boost.
          scalar = Map.get(ContextFit.predicate_morphology(si), edge.subject)
          compete(base, edge, subject, predicate, count, scalar,
            ContextFit.predicate_root_witnesses(si, edge.predicate))
      end
    else
      {:error, reason} -> Map.put(base, :status, reason)
    end
  end

  defp uncertainty(choice) do
    report = CompetitionMetrics.for_choice(choice)
    case report do
      %{status: status} ->
        entropy = Map.get(report, :normalized_entropy)
        relative = Map.get(report, :relative_margin)
        requested? = status in [:tied, :pruned_singleton] or
          (is_number(entropy) and entropy >= @entropy_trigger) or
          (is_number(relative) and relative <= @relative_trigger) or
          Map.get(report, :exact_sense_status) == :unresolved
        %{requested?: requested?, status: status, normalized_entropy: entropy,
          relative_margin: relative}
      _ -> %{requested?: false, status: :missing_competition_metrics}
    end
  end

  defp slate(si, index, pos) do
    token = Enum.find(List.wrap(Map.get(si, :tokens)), fn t ->
      Map.get(t, :index) == index and Map.get(t, :n, 1) == 1
    end)
    surface = if is_map(token), do: Map.get(token, :phrase)
    raw = unique_choice(Map.get(si, :lifg_choices), index)
    canon = unique_choice(Map.get(si, :semantic_choices), index)
    selected = if is_map(raw), do: Map.get(raw, :id)
    probs = if is_map(raw), do: Map.get(raw, :candidate_probs)
    metric = if is_map(raw), do: Map.get(raw, :lexical_competition)
    buckets = Map.get(si, :sense_candidates) || %{}
    bucket = Map.get(buckets, index) || Map.get(buckets, Integer.to_string(index)) || []
    atl = Map.get(si, :atl_slate) || %{}
    winners = List.wrap(Map.get(atl, :winners))
    cond do
      not is_binary(surface) or not is_binary(selected) or not is_map(canon) or
          Map.get(canon, :id) != selected or Map.get(canon, :kind) == :mwe or
          not Enum.any?(winners, &(Map.get(&1, :token_index) == index and Map.get(&1, :id) == selected)) ->
        {:error, :missing_canonical_atl_word}
      not is_map(probs) or map_size(probs) not in 1..@max_original or
          not is_map(metric) or Map.get(metric, :source) != :stage1_uncapped_softmax or
          Map.get(metric, :candidate_count) != map_size(probs) or
          not Enum.all?(probs, fn {id, p} -> is_binary(id) and is_number(p) and p > 0 and p <= 1 end) or
          abs(Enum.sum(Map.values(probs)) - 1.0) > 1.0e-5 ->
        {:error, :missing_complete_priors}
      not is_list(bucket) or length(bucket) > @max_original ->
        {:error, :candidate_budget_or_missing_records}
      true ->
        records = Map.new(Enum.filter(bucket, &is_map/1), &{Safe.get(&1, :id), &1})
        eligible = SignatureFilter.partition(probs, surface, [pos]).eligible
        if map_size(eligible) in 1..@max_senses and Map.has_key?(eligible, selected) and
             Enum.all?(Map.keys(probs), &Map.has_key?(records, &1)) do
          rows = Enum.map(eligible, fn {id, prior} ->
            candidate = Map.fetch!(records, id)
            %{id: id, prior: prior, candidate: candidate}
          end)
          {:ok, %{index: index, selected: selected, priors: probs, surface: surface,
            rows: rows, choice: raw}}
        else
          {:error, :incomplete_or_incompatible_slate}
        end
    end
  end

  defp unique_choice(choices, index) do
    case Enum.filter(List.wrap(choices), &(Map.get(&1, :token_index) == index)) do
      [choice] -> choice
      _ -> nil
    end
  end

  defp compete(base, edge, subject, predicate, count, scalar, all_witnesses) do
    subjects = Enum.map(subject.rows, &Map.put(&1, :terms, literal_terms(&1.candidate)))
    predicates = Enum.map(predicate.rows, fn row ->
      witnesses = ContextFit.finite_form_roots(row.candidate, predicate.surface)
      Map.put(row, :witnesses, witnesses)
    end)

    # A conflicting same-ID root, or a root-bearing verb excluded from the
    # scored slate, is missing competition evidence. Do not guess.
    scored_witnesses = predicates |> Enum.flat_map(& &1.witnesses) |> Enum.uniq() |> Enum.sort()
    complete_roots? = scored_witnesses == Enum.sort(Enum.uniq(all_witnesses))
    subject_surface = subject.surface |> String.trim() |> String.downcase()
    pairs = for a <- subjects, b <- predicates do
      matches = for witness <- b.witnesses,
        form <- Enum.uniq([witness.root, witness.root <> "ing"]),
        witness.root != subject_surface and form != subject_surface and
          String.length(form) >= 3 and MapSet.member?(a.terms, form),
        do: %{root: witness.root, predicate_sense_id: witness.id, matched_form: form}

      support = if matches == [], do: 0.0, else: 1.0
      prior = :math.log(a.prior) + :math.log(b.prior)
      %{subject_id: a.id, predicate_id: b.id, root_witnesses: b.witnesses,
        root_matches: matches, relational_support: support,
        lexical_log_prior: prior, joint_score: prior + @lambda * support}
    end
    ranked = Enum.sort_by(pairs, &{-&1.joint_score, &1.subject_id, &1.predicate_id})
    best = hd(ranked)
    current = Enum.find(ranked, &(&1.subject_id == subject.selected and &1.predicate_id == predicate.selected))
    runner_up = Enum.at(ranked, 1)
    gap = if runner_up, do: best.joint_score - runner_up.joint_score
    status = cond do
      not complete_roots? -> :incomplete_root_competition
      Enum.all?(predicates, &(&1.witnesses == [])) -> :no_attested_finite_root
      best.relational_support == 0 -> :no_positive_evidence
      is_nil(gap) -> :no_competition
      gap < @min_gap -> :joint_tie_or_weak_margin
      best.subject_id == subject.selected and best.predicate_id == predicate.selected ->
        :supported_existing_pair
      best.joint_score - current.joint_score < @min_gap -> :insufficient_joint_gain
      best.relational_support <= current.relational_support -> :no_relational_gain
      is_map(scalar) -> :scalar_cue_already_available
      true -> :revision_proposed
    end

    decisions = if status == :revision_proposed do
      [decision(subject, best.subject_id, edge, best),
        decision(predicate, best.predicate_id, edge, best)] |> Enum.reject(&is_nil/1)
    else
      []
    end
    Map.merge(base, %{status: status, pair_count: count, joint_gap: gap,
      scalar_morphology_cue: scalar, root_competition_complete?: complete_roots?,
      current_pair: current, preferred_pair: best, competing_hypotheses: Enum.take(ranked, 8),
      predicate_alternatives: Enum.map(predicates, &Map.take(&1, [:id, :prior, :witnesses])),
      positive_pairs: Enum.count(pairs, &(&1.relational_support > 0)),
      decisions: decisions})
  end

  defp literal_terms(candidate) do
    raw = Safe.get(candidate, :definition)
    tags = List.wrap(Safe.get(candidate, :semantic_atoms))
    if is_binary(raw) and String.length(raw) <= 1200 do
      text = String.downcase(raw)
      if Regex.match?(~r/\b(?:not|without|rather than|as opposed to|unlike|instead of|figurative(?:ly)?|metaphorical|form-of|alt-of|abbreviation|initialism|acronym)\b/u, text) or
           Enum.any?(tags, &(&1 in ~w(tag:figuratively tag:figurative tag:form-of tag:alt-of tag:abbreviation tag:initialism tag:acronym))) do
        MapSet.new()
      else
        text |> String.replace(~r/\A\s*(?:\([^)]{1,160}\)\s*)+/u, "")
        |> then(&Regex.scan(~r/\p{L}+/u, &1))
        |> Enum.map(&hd/1) |> MapSet.new()
      end
    else
      MapSet.new()
    end
  end

  defp decision(slate, id, edge, best) do
    if id != slate.selected do
      %{kind: :conceptual_pair_revision, token_index: slate.index, selected_id: slate.selected,
        proposed_id: id, revision?: true, posterior: slate.priors,
        probability_kind: :unchanged_lexical_prior, reason: :finite_predicate_dictionary_root_overlap,
        pair_indices: [edge.subject, edge.predicate],
        pair_witness_ids: %{edge.subject => best.subject_id, edge.predicate => best.predicate_id},
        joint_score: best.joint_score, adjustments: [], exact_sense_verified?: false}
    end
  end
end
