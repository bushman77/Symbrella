defmodule Brain.LIFG.CandidatePruning do
  @moduledoc """
  P-058: physically remove incompatible records from the merged scoring
  buckets, without copying definitions to a second candidate slate.
  Active cells remain available as independent grammar/retrieval evidence.
  A surviving probability is conditional on this restricted competition.
  """
  alias Brain.Utils.Safe

  def prune(si, buckets, constraints) when is_map(si) and is_map(buckets) and is_list(constraints) do
    if constraints == [] or length(constraints) > 8 do
      {si, buckets}
    else
      {filtered, entries} = Enum.reduce(constraints, {buckets, []}, fn c, {acc, entries} ->
        case prune_slot(si, acc, c) do
          {:ok, kept, entry} -> {Map.put(acc, c.token_index, kept), [entry | entries]}
          :skip -> {acc, entries}
        end
      end)
      entries = Enum.reverse(entries)
      # Only overwrite actual changed slots, not unrelated fallback buckets.
      out = Enum.reduce(entries, si, fn entry, current ->
        index = entry.token_index
        kept = Map.fetch!(filtered, index)
        current
        |> Map.update(:sense_candidates, %{index => kept}, &Map.put(&1 || %{}, index, kept))
        |> Map.update(:candidates_by_token, %{}, fn
          %{} = other -> Map.drop(other, [index, Integer.to_string(index)])
          _ -> %{}
        end)
      end)
      report = %{status: if(entries == [], do: :no_eligible_elimination, else: :pruned),
        stage: :pre_stage1_scoring, constraints: constraints, eliminations: entries,
        before_count: count(buckets), after_count: count(filtered),
        removed_count: count(buckets) - count(filtered),
        before_bucket_external_bytes: :erlang.external_size(buckets),
        after_bucket_external_bytes: :erlang.external_size(filtered),
        score_kind: :conditional_on_structural_pruning, exact_sense_verified?: false,
        factual_authority?: false, active_cells_retained?: true}
      # A normal fallback rerun may see an already pruned bucket. Keep a
      # bounded record of the first pass, not another copy of its definitions.
      prior = Map.get(si, :candidate_pruning)
      report = if is_map(prior) and Map.get(prior, :constraints) == constraints do
        prior_entries = List.wrap(Map.get(prior, :eliminations))
        combined = (prior_entries ++ entries)
          |> Enum.group_by(& &1.token_index)
          |> Enum.map(fn {_, passes} ->
            first = hd(passes)
            Map.merge(first, %{removed_ids: passes |> Enum.flat_map(& &1.removed_ids) |> Enum.uniq() |> Enum.sort()})
          end)
          |> Enum.sort_by(& &1.token_index)
        Map.merge(report, %{eliminations: combined,
          removed_count: Enum.sum(Enum.map(combined, &length(&1.removed_ids))),
          before_count: prior.before_count,
          before_bucket_external_bytes: prior.before_bucket_external_bytes,
          status: if(combined == [], do: :no_eligible_elimination, else: :pruned)})
      else
        report
      end
      :telemetry.execute([:brain, :lifg, :candidate_pruning],
        %{before: report.before_count, after: report.after_count, removed: report.removed_count},
        Map.drop(report, [:constraints]))
      {Map.put(out, :candidate_pruning, report), filtered}
    end
  end

  defp prune_slot(si, buckets, %{token_index: index, surface: surface, pos: pos} = constraint)
       when is_integer(index) and is_binary(surface) and is_binary(pos) do
    token = Enum.find(List.wrap(Map.get(si, :tokens)), fn t ->
      Safe.get(t, :index) == index and Safe.get(t, :n, 1) == 1
    end)
    actual = if is_map(token), do: Safe.get(token, :phrase)
    bucket = Map.get(buckets, index)
    # Do not remove synthesized, entity, foreign-lemma or phrase candidates.
    # A mixed or incomplete bucket is left intact rather than guessing.
    if is_binary(actual) and normalize(actual) == surface and is_list(bucket) and
         length(bucket) in 2..256 and not Map.has_key?(buckets, Integer.to_string(index)) and
         Enum.all?(bucket, &dictionary_word?(&1, surface)) do
      {kept, removed} = Enum.split_with(bucket, &(sense_pos(Safe.get(&1, :id)) == pos))
      if kept != [] and removed != [] do
        {:ok, kept, Map.merge(constraint, %{before: length(bucket), after: length(kept),
          removed_ids: removed |> Enum.map(&Safe.get(&1, :id)) |> Enum.uniq() |> Enum.sort()})}
      else
        :skip
      end
    else
      :skip
    end
  end
  defp prune_slot(_, _, _), do: :skip

  defp dictionary_word?(record, surface) do
    case Safe.get(record, :id) do
      id when is_binary(id) ->
        case String.split(id, "|", parts: 3) do
          [^surface, pos, sense] -> pos != "phrase" and pos != "system" and
            Regex.match?(~r/\A[0-9]+\z/u, sense)
          _ -> false
        end
      _ -> false
    end
  end

  defp sense_pos(id), do: Enum.at(String.split(id, "|", parts: 3), 1)
  defp normalize(text), do: text |> String.trim() |> String.downcase()
    |> String.replace(~r/^\p{P}+|\p{P}+$/u, "")
  defp count(buckets), do: Enum.reduce(buckets, 0, fn {_, rows}, n -> n + length(List.wrap(rows)) end)
end
