defmodule Brain.Hippocampus.Window do
  @moduledoc """
  Rolling window utils for Hippocampus (append-or-refresh head; trim).
  """
  alias Brain.Hippocampus.Dup

  @type episode :: %{slate: map(), meta: map(), norms: MapSet.t()}

  @spec append_or_refresh_head([{non_neg_integer(), episode()}], episode(), pos_integer()) ::
          [{non_neg_integer(), episode()}]
  def append_or_refresh_head(window, %{} = new_ep, keep) when is_integer(keep) and keep > 0 do
    now = System.system_time(:millisecond)

    case window do
      [{_at_head, ep_head} | tail] ->
        if dedup_same_episode?(ep_head, new_ep) do
          refreshed =
            ep_head
            |> Dup.bump_dup_count()

          trim([{now, refreshed} | tail], keep)
        else
          trim([{now, new_ep} | window], keep)
        end

      [] ->
        trim([{now, new_ep}], keep)
    end
  end

  @doc """
  Rehydrate already persisted episodes using their original UTC insertion times.
  Distinct database rows remain distinct, even if they have identical cues.
  Invalid or missing timestamps are skipped rather than presented as recent.
  """
  @spec restore_persisted([episode()], pos_integer()) :: [{non_neg_integer(), episode()}]
  def restore_persisted(episodes, keep) when is_list(episodes) and is_integer(keep) and keep > 0 do
    episodes
    |> Enum.flat_map(fn
      %{meta: %{inserted_at: inserted_at}} = episode ->
        case persisted_timestamp(inserted_at) do
          at when is_integer(at) and at >= 0 -> [{at, episode}]
          _ -> []
        end

      _ ->
        []
    end)
    |> Enum.sort_by(fn {at, _} -> at end, :desc)
    |> trim(keep)
  end

  defp persisted_timestamp(%NaiveDateTime{} = at),
    do: at |> DateTime.from_naive!("Etc/UTC") |> DateTime.to_unix(:millisecond)

  defp persisted_timestamp(%DateTime{} = at), do: DateTime.to_unix(at, :millisecond)
  defp persisted_timestamp(_), do: nil

  defp dedup_same_episode?(ep1, ep2) do
    MapSet.equal?(Map.get(ep1, :norms, MapSet.new()), Map.get(ep2, :norms, MapSet.new())) and
      dedup_scope_key(Map.get(ep1, :meta, %{})) == dedup_scope_key(Map.get(ep2, :meta, %{})) and
      same_conversation_experience?(Map.get(ep1, :meta, %{}), Map.get(ep2, :meta, %{}))
  end

  # Do not collapse distinct session-bound observations or outcomes.
  defp same_conversation_experience?(a, b) when is_map(a) and is_map(b) do
    session_a = field(a, :session_id)
    session_b = field(b, :session_id)

    if is_nil(session_a) and is_nil(session_b) do
      true
    else
      session_a == session_b and field(a, :sentence) == field(b, :sentence) and
        field(a, :comprehension_outcome) == field(b, :comprehension_outcome)
    end
  end

  defp same_conversation_experience?(_, _), do: false
  defp field(meta, key), do: Map.get(meta, key) || Map.get(meta, Atom.to_string(key))

  defp dedup_scope_key(meta) when is_map(meta) do
    scope = meta[:scope] || meta["scope"]

    cond do
      is_map(scope) ->
        {:scope, Enum.sort(scope)}

      Map.has_key?(meta, :tenant) or Map.has_key?(meta, "tenant") ->
        {:tenant, meta[:tenant] || meta["tenant"]}

      Map.has_key?(meta, :conv_id) or Map.has_key?(meta, "conv_id") ->
        {:conv_id, meta[:conv_id] || meta["conv_id"]}

      true ->
        :global
    end
  end

  defp dedup_scope_key(_), do: :global

  @spec trim([{non_neg_integer(), episode()}], pos_integer()) ::
          [{non_neg_integer(), episode()}]
  def trim(window, keep) when is_integer(keep) and keep > 0, do: Enum.take(window, keep)
  def trim(window, _), do: window
end
