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

  @word ~r/\A[\p{L}][\p{L}\p{M}'-]{0,39}\z/u
  @containment ~r/\A(?:the|a|an) ([\p{L}][\p{L}\p{M}'-]{0,39}) is in ((?:the|a|an) [\p{L}][\p{L}\p{M}'-]{0,39}(?: [\p{L}][\p{L}\p{M}'-]{0,39})?)\z/u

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
         true <- is_binary(noun) and Regex.match?(@word, noun) and surface == "the " <> noun,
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
