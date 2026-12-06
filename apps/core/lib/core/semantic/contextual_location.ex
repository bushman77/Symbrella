defmodule Core.Semantic.ContextualLocation do
  @moduledoc """
  Owner-scoped episodic recollection for an already validated, affirmative
  containment report. Retrieval matches the requested relation and subject,
  not the wording of earlier questions. Uses the existing durable spatial
  observation index; never promotes reports to facts or writes WM directly.

  Legacy episodes without a stable owner are not backfilled or searched.
  A local deployment uses the same trusted memory_owner_id setting as
  SpatialDialogue; deployments with multiple owners must supply isolated
  owner configuration. Setting it to nil/false disables this path.
  """

  alias Core.Semantic.{AssertionBoundary, ProvisionalInterpretation}
  alias Core.Brain.Runtime

  @entity_key ~r/\A[\p{L}][\p{L}\p{M}'-]{0,39}(?: [\p{L}][\p{L}\p{M}'-]{0,39})?\z/u
  @containment ~r/\A(?:the|a|an) ([\p{L}][\p{L}\p{M}'-]{0,39}(?: [\p{L}][\p{L}\p{M}'-]{0,39})?) is in ((?:the|a|an) [\p{L}][\p{L}\p{M}'-]{0,39}(?: [\p{L}][\p{L}\p{M}'-]{0,39})?)\z/u
  @max_containment_links 4

  @doc "Persist only the revalidated current user report, never a recalled report."
  def remember(si, opts) when is_map(si) and is_list(opts) do
    with true <- enabled?(opts),
         true <- Keyword.get(opts, :persist_episodes) != false,
         true <- Keyword.get(opts, :hippocampus_encode?, true) != false,
         %{experience_origin: :user_turn, source: source, session_id: session,
           sentence: sentence} <- si,
         true <- source in [:prod, :user] and valid_session?(session),
         owner when is_binary(owner) <- memory_owner(),
         true <- Runtime.pid_alive?(Brain.Hippocampus),
         {:ok, %{operation: :report_location, reported_location: report}} <-
           ProvisionalInterpretation.verified(si),
         true <- source_matches?(sentence, report.subject, report.subject_surface, report.container,
           report.source_turn_sha256) do
      slate = %{sentence: sentence, tokens: [report.subject, report.container],
        winners: [%{lemma: report.subject}]}

      meta = %{
        kind: :user_reported_spatial,
        subject: :user,
        provenance: :user_statement,
        owner: owner,
        session_id: session,
        object_key: report.subject,
        object: report.subject,
        position: "in",
        location: report.container,
        report_schema: "bounded_containment_v1",
        subject_surface: report.subject_surface,
        source_turn_sha256: report.source_turn_sha256,
        tags: ["user_reported_spatial", "episodic"]
      }

      result = Brain.Hippocampus.encode_user_observation(slate, meta)
      Runtime.emit([:core, :hippocampus, :contextual_location], %{count: 1},
        %{operation: :encode, outcome: if(result == :ok, do: :persisted, else: :failed),
          factual_authority?: false})
      result
    else
      _ -> :not_applicable
    end
  rescue
    _ -> {:error, :memory_unavailable}
  catch
    :exit, _ -> {:error, :memory_unavailable}
  end

  def remember(_, _), do: :not_applicable

  @doc "Supply a bounded historical report only when current session context lacks one."
  def enrich_context(si, %{reported_location: nil, provisional_interpretation: %{
        operation: :locate_entity} = reference} = context, opts) do
    if enabled?(opts) do
      case recall(si) do
        %{} = report ->
          reference = reference
            |> Map.put(:referent_status, :candidate_owner_recollection)
            |> Map.put(:antecedent_candidates, [report.subject_surface])
            |> Map.put(:missing, List.delete(reference.missing, :location))
            |> Map.put(:evidence, Enum.uniq(reference.evidence ++ [:owner_scoped_episodic_report]))

          context
          |> Map.put(:reported_location, report)
          |> Map.put(:provisional_interpretation, reference)

        _ -> context
      end
    else
      context
    end
  end

  def enrich_context(_, context, _), do: context

  @doc "Retrieve only an exact, definite location question using the stable owner."
  def recall(%{experience_origin: :user_turn, source: source, session_id: session} = si)
      when source in [:prod, :user] do
    with true <- valid_session?(session),
         owner when is_binary(owner) <- memory_owner(),
         true <- Runtime.pid_alive?(Brain.Hippocampus),
         {:ok, %{operation: :locate_entity, requested_relation: :location,
                 target: %{lemma: noun, surface: surface}}} <- ProvisionalInterpretation.verified(si),
         true <- is_binary(noun) and Regex.match?(@entity_key, noun) and surface == "the " <> noun,
         %{report_schema: :bounded_containment_v1, object: ^noun, position: "in",
           location: container, provenance: :user_reported, session_id: prior,
           episode_id: id, original_sentence: sentence, source_turn_sha256: digest,
           subject_surface: subject_surface} <- Brain.Hippocampus.user_observation(owner, noun),
         true <- valid_session?(prior) and is_integer(id) and id > 0,
         true <- source_matches?(sentence, noun, subject_surface, container, digest) do
      report = %{
        subject: noun,
        subject_surface: subject_surface,
        relation: :in,
        container: container,
        source: :speaker_report,
        source_turn_sha256: digest,
        source_episode_id: id,
        memory_source: :owner_scoped_hippocampal_report,
        recollection_scope: if(prior == session, do: :same_session, else: :cross_session),
        factual_authority?: false
      }

      Runtime.emit([:core, :hippocampus, :contextual_location], %{count: 1},
        %{operation: :retrieve, outcome: :matched, scope: report.recollection_scope,
          factual_authority?: false})
      report
    else
      _ -> nil
    end
  rescue
    _ -> nil
  catch
    :exit, _ -> nil
  end

  def recall(_), do: nil

  @doc """
  Produce a single, turn-bound conversational subject, not a factual identity.
  Explicit location questions may establish a referent even without a retrieved
  location. Only the existing admitted comprehension frame may carry it onward.
  """
  def attach_referential_focus(si, context, _opts) do
    # Referent continuity belongs to comprehension, not episodic retrieval.
    # MemoryFastPathContinuity deliberately disables episodes and response
    # generation while still admitting current-turn comprehension to WM.
    with %{experience_origin: :user_turn, source: source, session_id: session,
           sentence: sentence} <- si,
         true <- source in [:prod, :user] and valid_session?(session),
         owner when is_binary(owner) <- memory_owner(),
         digest when is_binary(digest) <- Map.get(context, :turn_sha256),
         true <- is_binary(sentence) and digest == digest_text(sentence),
         {noun, basis} <- focus_subject(si, context),
         true <- is_binary(noun) and Regex.match?(@entity_key, noun),
         true <- consistent_focus?(context, noun) do
      focus = %{
        subject: noun, subject_surface: "the " <> noun,
        basis: basis, scope: :same_session, owner_sha256: digest_text(owner),
        turn_sha256: digest, factual_authority?: false,
        verification: :conversation_context_only
      }

      report =
        Map.get(context, :reported_location) ||
          get_in(context, [:location_comparison, :latest_report])

      focus = if is_map(report), do: Map.merge(focus,
        Map.take(report, [:source_episode_id, :source_turn_sha256])), else: focus

      Map.put(context, :referential_focus, focus)
    else
      _ -> Map.put(context, :referential_focus, nil)
    end
  end

  defp focus_subject(si, context) do
    case ProvisionalInterpretation.verified(si) do
      {:ok, %{operation: :report_location, target: %{lemma: noun},
              reported_location: report}} ->
        if Map.get(context, :reported_location) == report,
          do: {noun, :reported_location}, else: nil

      _ ->
        case explicit_where_subject(si) do
          noun when is_binary(noun) -> {noun, :explicit_location_question}
          _ ->
            case verified_polar_question(si) do
              %{subject_surface: "the " <> noun} -> {noun, :explicit_location_question}
              %{subject_surface: "it"} ->
                case Map.get(context, :location_comparison) do
                  %{subject: noun, binding: :admitted_location_focus,
                    factual_authority?: false} ->
                    {noun, :contextual_location_comparison}
                  _ -> nil
                end
              _ -> nil
            end
        end
    end
  end

  # Revalidate the whole explicit subject independently of the availability
  # of a location report or of the broader sentence-meaning composer.
  defp explicit_where_subject(%{sentence: sentence} = si) when is_binary(sentence) do
    with true <- byte_size(sentence) <= 180 and String.valid?(sentence),
         [_, description] <- Regex.run(~r/\A\s*where\s+is\s+the\s+([\p{L}][\p{L}\p{M}'-]{0,39}(?:\s+[\p{L}][\p{L}\p{M}'-]{0,39})?)\s*\??\s*\z/iu, sentence),
         words <- description |> String.downcase() |> String.split(~r/\s+/u, trim: true),
         noun <- Enum.join(words, " "),
         nodes <- Core.Syntax.Signatures.chart_nodes(si),
         true <- Enum.map(nodes, & &1.index) == Enum.to_list(0..(length(words) + 2)),
         true <- Enum.map(nodes, & &1.word) == ["where", "is", "the" | words],
         true <- Core.Semantic.LexicalWitness.attested_pos?(si, List.last(words), "noun"),
         true <- length(words) == 1 or
           Core.Semantic.LexicalWitness.attested_pos?(si, hd(words), "adjective") do
      noun
    else
      _ -> nil
    end
  end

  defp explicit_where_subject(_), do: nil

  # Two different evidence-bearing subjects are a conflict, not a license to
  # guess. Containers are landmarks, never additional antecedent candidates.
  defp consistent_focus?(context, noun) do
    subjects = [
      get_in(context, [:reported_location, :subject]),
      get_in(context, [:location_comparison, :subject]),
      get_in(context, [:provisional_interpretation, :target, :lemma])
    ]
    |> Enum.reject(&is_nil/1)
    |> Enum.uniq()

    Enum.all?(subjects, &(&1 == noun))
  end

  defp digest_text(text), do: :crypto.hash(:sha256, text) |> Base.encode16(case: :lower)

  @doc "Build evidence for a polar question before canonical WM admission."
  def compare_context(si, context, opts) do
    with true <- enabled?(opts),
         %{experience_origin: :user_turn, source: source, session_id: session} <- si,
         true <- source in [:prod, :user] and valid_session?(session),
         %{} = question <- verified_polar_question(si),
         {:ok, noun, binding} <- bind_question_subject(question, si, session),
         %{} = comparison <- compare_reports(question, noun, binding, session) do
      context
      |> Map.put(:location_comparison, comparison)
      |> Map.put(:topic, noun)
      |> Map.put(:topic_source, :episodic_relation_comparison)
      |> Map.put(:requested_relation, :location)
      |> Map.put(:interpretation_status, :provisional)
      |> Map.put(:provisional_interpretation, %{
        status: :provisional, operation: :compare_location, speech_act: :question,
        target: %{lemma: noun, surface: "the " <> noun},
        requested_relation: :location, referent_status: :contextual_candidate,
        antecedent_candidates: ["the " <> noun],
        evidence: [:copular_question, :owner_scoped_episodic_reports],
        missing: [:independent_verification], factual_authority?: false,
        verification: :conversation_context_only
      })
    else
      _ -> context
    end
  end

  @doc "Recheck the admitted current-turn comparison against the durable source."
  def verified_comparison(%{experience_origin: :user_turn, source: source, session_id: session,
         sentence: sentence, wm_context: %{turn_sha256: digest,
           location_comparison: comparison} = context} = si)
      when source in [:prod, :user] and is_binary(sentence) do
    with true <- enabled?([]) and valid_session?(session),
         true <- digest == (:crypto.hash(:sha256, sentence) |> Base.encode16(case: :lower)),
         ^context <- Core.Brain.WM.Comprehension.admitted_context(session),
         %{} = question <- verified_polar_question(si),
         %{subject: noun, binding: binding} <- comparison,
         true <- valid_comparison_binding?(question, noun, binding),
         ^comparison <- compare_reports(question, noun, binding, session) do
      {:ok, comparison}
    else
      _ -> :not_applicable
    end
  end

  def verified_comparison(_), do: :not_applicable

  defp verified_polar_question(si) do
    case Core.Syntax.Signatures.polar_location_question(si) do
      %{} = signature ->
        if signature in List.wrap(Map.get(si, :sentence_signatures)), do: signature
      _ -> nil
    end
  end

  defp bind_question_subject(%{subject_surface: "the " <> noun}, _si, _session) do
    if Regex.match?(@entity_key, noun), do: {:ok, noun, :explicit_subject}, else: :error
  end

  defp bind_question_subject(%{subject_surface: "it"}, _si, session) do
    # Read the authoritative preceding frame directly. The copied SI context
    # may be absent or stale after intermediate semantic stages. Never bind
    # from a caller-supplied topic or from another session's memory.
    with owner when is_binary(owner) <- memory_owner(),
         %{turn_sha256: digest, referential_focus: %{
           subject: noun, subject_surface: surface, turn_sha256: digest,
           scope: :same_session, owner_sha256: owner_digest,
           basis: basis, factual_authority?: false,
           verification: :conversation_context_only}} = previous <-
           Core.Brain.WM.Comprehension.admitted_context(session),
         true <- owner_digest == digest_text(owner),
         true <- basis in [:reported_location, :explicit_location_question,
           :contextual_location_comparison],
         true <- is_binary(noun) and Regex.match?(@entity_key, noun) and surface == "the " <> noun,
         true <- consistent_focus?(previous, noun) do
      {:ok, noun, :admitted_location_focus}
    else
      _ -> :error
    end
  end

  defp valid_comparison_binding?(%{subject_surface: "it"}, noun, :admitted_location_focus),
    do: is_binary(noun) and Regex.match?(@entity_key, noun)
  defp valid_comparison_binding?(%{subject_surface: surface}, noun, :explicit_subject),
    do: is_binary(noun) and surface == "the " <> noun
  defp valid_comparison_binding?(_, _, _), do: false

  defp compare_reports(question, noun, binding, session) do
    with owner when is_binary(owner) <- memory_owner(),
         true <- Runtime.pid_alive?(Brain.Hippocampus),
         [latest | history] <- Brain.Hippocampus.user_observation_history(owner, noun, 8),
         %{} = current <- validated_report(latest, noun, session) do
      # Distinguish exact container names; never infer that a different
      # named container is a physically exclusive location.
      older = history
        |> Enum.map(&validated_report(&1, noun, session))
        |> Enum.reject(&is_nil/1)

      requested = question.container
      matching_prior = Enum.find(older, &(&1.container == requested))
      previous = Enum.find(older, &(&1.container != current.container))

      # A direct mismatch is not a proof of exclusion. Follow the latest
      # definite containment links, never the historical alternative locations.
      search = if current.container == requested do
        %{status: :direct_match, inference: nil}
      else
        containment_search(owner, session, current, requested)
      end

      status = cond do
        current.container == requested -> :matches_latest_report
        is_map(search.inference) -> :inferred_containment
        true -> :different_from_latest_report
      end

      %{
        subject: noun, binding: binding, relation: :in,
        requested_container: requested, temporal_scope: question.temporal_scope,
        status: status, containment_search: search.status,
        derived_location: search.inference,
        prior_requested_report: matching_prior,
        previous_distinct_report: previous, latest_report: current,
        history_limit: 8, factual_authority?: false
      }
    else
      _ -> nil
    end
  rescue
    _ -> nil
  catch
    :exit, _ -> nil
  end

  # Walk only exact definite names, retaining the actual newest report for
  # each edge. An indefinite container does not identify a unique next node.
  # Reject cycles anywhere in the explored chain, even after a target match.
  defp containment_search(owner, session, current, requested) do
    with "the " <> key <- current.subject_surface,
         true <- key == current.subject,
         "the " <> _ <- requested do
      case walk_containment(owner, session, [current], MapSet.new([key])) do
        {:cycle, _} ->
          %{status: :cycle_detected, inference: nil}

        {termination, links} ->
          case Enum.find_index(links, &(&1.container == requested)) do
            index when is_integer(index) and index >= 1 ->
              premises = Enum.take(links, index + 1)
              %{status: :matched_chain, inference: %{
                subject: current.subject, subject_surface: current.subject_surface,
                relation: :in, container: requested,
                rule: :transitive_containment, premises: premises,
                source_episode_ids: Enum.map(premises, & &1.source_episode_id),
                source: :derived_from_speaker_reports, factual_authority?: false,
                assumptions: [:same_named_entities, :contemporaneous_latest_reports]
              }}

            _ -> %{status: termination, inference: nil}
          end
      end
    else
      _ -> %{status: :unbound_entity, inference: nil}
    end
  end

  defp walk_containment(owner, session, links, visited) do
    case List.last(links).container do
      "the " <> key ->
        cond do
          MapSet.member?(visited, key) ->
            {:cycle, links}

          length(links) >= @max_containment_links ->
            {:depth_limit, links}

          not Regex.match?(@entity_key, key) ->
            {:unbound_entity, links}

          true ->
            # A legacy head-keyed placement for exactly this descriptive
            # entity may be a later update. Conservatively abstain rather
            # than join a potentially superseded typed edge.
            case latest_definite_link(owner, key, session) do
              %{} = next ->
                walk_containment(owner, session, links ++ [next], MapSet.put(visited, key))

              _ -> {:no_valid_next_link, links}
            end
        end

      _ -> {:unbound_entity, links}
    end
  end

  defp latest_definite_link(owner, key, session) do
    head = key |> String.split(" ", trim: true) |> List.last()
    legacy = if head != key, do: Brain.Hippocampus.user_observation(owner, head)

    # Never treat a bare head as equivalent to a descriptive key. A legacy
    # exact-object movement cannot be ordered safely without provenance.
    legacy_conflict? = match?(%{object: ^key}, legacy) and
      not match?(%{report_schema: :bounded_containment_v1}, legacy)

    unless legacy_conflict? do
      case validated_report(Brain.Hippocampus.user_observation(owner, key), key, session) do
        %{subject_surface: "the " <> ^key} = report -> report
        _ -> nil
      end
    end
  end

  defp validated_report(%{report_schema: :bounded_containment_v1, object: noun,
        position: "in", location: container, provenance: :user_reported,
        session_id: prior, episode_id: id, original_sentence: sentence,
        source_turn_sha256: digest, subject_surface: surface}, noun, session) do
    if valid_session?(prior) and is_integer(id) and id > 0 and
         source_matches?(sentence, noun, surface, container, digest) do
      %{subject: noun, subject_surface: surface, container: container,
        relation: :in, source: :speaker_report, source_episode_id: id,
        source_turn_sha256: digest, recollection_scope: if(prior == session,
          do: :same_session, else: :cross_session), factual_authority?: false}
    end
  end

  defp validated_report(_, _, _), do: nil

  # Revalidate the SQL-backed original sentence, not the assistant's earlier
  # response or arbitrary stored metadata. Full-sentence boundary rejects
  # questions, negation, quotation, hypotheticals and mixed turns.
  defp source_matches?(sentence, noun, surface, container, digest)
      when is_binary(sentence) and byte_size(sentence) <= 180 and
           is_binary(noun) and is_binary(surface) and is_binary(container) and
           is_binary(digest) do
    if String.valid?(sentence) and AssertionBoundary.admissible?(sentence, :spatial_v1) do
      normalized = sentence
        |> String.downcase()
        |> String.trim()
        |> String.trim_trailing(".")
        |> String.trim()
        |> String.replace(~r/\s+/u, " ")

      actual_digest = :crypto.hash(:sha256, sentence) |> Base.encode16(case: :lower)

      case Regex.run(@containment, normalized) do
        [_, ^noun, ^container] ->
          actual_digest == digest and
            Enum.any?(["the", "a", "an"], fn article ->
              surface == article <> " " <> noun and String.starts_with?(normalized, surface <> " is in ")
            end)

        _ -> false
      end
    else
      false
    end
  end

  defp source_matches?(_, _, _, _, _), do: false

  defp valid_session?(value) when is_binary(value) and byte_size(value) in 1..256,
    do: String.valid?(value) and String.trim(value) != ""
  defp valid_session?(_), do: false

  defp memory_owner do
    case Application.get_env(:symbrella, :memory_owner_id, "local-primary") do
      id when is_binary(id) and byte_size(id) in 1..128 ->
        if String.valid?(id) and String.trim(id) != "", do: id
      _ -> nil
    end
  end

  defp enabled?(opts),
    do: Keyword.get(opts, :episodes, true) != false and
      Application.get_env(:brain, :episodes_mode, :on) != :off and
      Application.get_env(:core, :contextual_location_recall?, true) == true
end
