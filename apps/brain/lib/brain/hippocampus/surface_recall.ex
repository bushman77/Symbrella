defmodule Brain.Hippocampus.SurfaceRecall do
  @moduledoc """
  Read-only, same-session shadow retrieval of observed terms omitted from
  the lexical-winner index. Reconstructs a separate surface index from the
  retained original sentence, including legacy and warmed episodes when
  that sentence is available. No lexical identity or factual authority is
  inferred; only bounded aggregate receipts leave this observer.
  """
  @max_bytes 8192
  @max_terms 128
  @max_window 300
  @limit 3
  @states [:hit, :miss, :no_session, :no_cues, :disabled, :unavailable, :failed]
  @counts [:legacy_attached_count, :cue_count, :matching_episode_count,
           :shadow_candidate_count, :prior_uninterpreted_count,
           :prior_provisional_count, :prior_structure_count, :prior_unknown_count]

  @doc "Observed surface words, never a lexical sense or a verified fact."
  def surface_terms(sentence) when is_binary(sentence) and byte_size(sentence) <= @max_bytes do
    if String.valid?(sentence) do
      ~r/[\p{L}\p{N}]+(?:['’][\p{L}\p{N}]+)*/u
      |> Regex.scan(sentence)
      |> Enum.take(@max_terms)
      |> Enum.map(fn [term] -> String.downcase(term) end)
      |> MapSet.new()
    else
      MapSet.new()
    end
  end
  def surface_terms(_), do: MapSet.new()

  @doc "Find prior experiences whose observed surface words were absent from their lexical index."
  def observe(sentence, session, window, legacy_count) when is_list(window) do
    cues = surface_terms(sentence)
    base = %{version: 1, legacy_attached_count: legacy_count, cue_count: MapSet.size(cues)}

    cond do
      not valid_session?(session) ->
        Map.put(base, :status, :no_session)
      MapSet.size(cues) == 0 ->
        Map.put(base, :status, :no_cues)
      true ->
        matches =
          window
          |> Enum.take(@max_window)
          |> Enum.flat_map(&candidate(&1, session, cues))
          |> Enum.sort_by(fn {at, overlap, _} -> {overlap, at} end, :desc)

        selected = Enum.take(matches, @limit)
        outcomes = Enum.frequencies_by(selected, fn {_, _, status} -> status end)
        Map.merge(base, %{
          status: if(selected == [], do: :miss, else: :hit),
          matching_episode_count: length(matches),
          shadow_candidate_count: length(selected),
          prior_uninterpreted_count: Map.get(outcomes, :not_yet_interpreted, 0),
          prior_provisional_count: Map.get(outcomes, :provisional, 0),
          prior_structure_count: Map.get(outcomes, :structurally_interpreted, 0),
          prior_unknown_count: Map.get(outcomes, :not_observed, 0)
        })
    end
  end
  def observe(_, _, _, _), do: %{version: 1, status: :failed}

  defp candidate({at, %{meta: meta, norms: norms}}, session, cues)
       when is_integer(at) and is_map(meta) do
    # Ordinary conversational episodes only; exclude typed facts and other sessions.
    if field(meta, :session_id) == session and is_nil(field(meta, :kind)) and
         field(meta, :self?) not in [true, "true"] and field(meta, :autobiographical?) not in [true, "true"] do
      surface = surface_terms(field(meta, :sentence))
      case lexical_set(norms) do
        %MapSet{} = lexical ->
          overlap = surface |> MapSet.difference(lexical) |> MapSet.intersection(cues) |> MapSet.size()
          if overlap > 0, do: [{at, overlap, outcome(field(meta, :comprehension_outcome))}], else: []
        _ -> []
      end
    else
      []
    end
  end
  defp candidate(_, _, _), do: []

  defp lexical_set(%MapSet{} = values), do: lexical_set(MapSet.to_list(values))
  defp lexical_set(values) when is_list(values) do
    values
    |> Enum.filter(&is_binary/1)
    |> Enum.flat_map(fn value ->
      if String.valid?(value) and byte_size(value) <= @max_bytes do
        String.split(String.downcase(value), ~r/\s+/, trim: true)
      else
        []
      end
    end)
    |> MapSet.new()
  end
  defp lexical_set(_), do: nil
  defp field(map, key), do: Map.get(map, key) || Map.get(map, Atom.to_string(key))

  defp valid_session?(value) when is_binary(value) and byte_size(value) in 1..256,
    do: String.valid?(value) and String.trim(value) != ""
  defp valid_session?(_), do: false

  defp outcome(value) when value in [:not_yet_interpreted, :provisional, :structurally_interpreted],
    do: value
  defp outcome("not_yet_interpreted"), do: :not_yet_interpreted
  defp outcome("provisional"), do: :provisional
  defp outcome("structurally_interpreted"), do: :structurally_interpreted
  defp outcome(_), do: :not_observed

  @doc "Allowlisted observation only; no episode payload, terms, session ID or live influence."
  def receipt(%{version: 1, status: status} = raw) when status in @states do
    counts =
      for key <- @counts, value = Map.get(raw, key),
          is_integer(value) and value >= 0 and value <= 10_000,
          into: %{}, do: {key, value}

    Map.merge(counts, %{version: 1, status: status, mode: :shadow_only,
                       live_influence: :not_applied})
  end
  def receipt(_), do: %{}
end
