defmodule Brain.LIFG.SignatureFilter do
  @moduledoc """
  Reversible candidate views for replayed grammatical hypotheses.
  Neither the original candidate records nor their scores are removed.
  """
  alias Brain.Utils.Safe
  @features %{
    pos_noun: ["noun"], pos_verb: ["verb"], pos_adjective: ["adjective"],
    pos_determiner: ["determiner"], pos_preposition: ["preposition"],
    pos_pronoun: ["pronoun"], pos_adverb: ["adverb"], pos_auxiliary: ["auxiliary"],
    pos_noun_or_pronoun: ["noun", "pronoun"]
  }

  def partition(priors, surface, positions) when is_map(priors) and is_binary(surface) and is_list(positions) do
    word = String.downcase(String.trim(surface))
    {eligible, suppressed} = Enum.split_with(priors, fn
      {id, _} when is_binary(id) ->
        case String.split(id, "|", parts: 3) do
          [^word, pos, sense] -> pos in positions and sense != "fallback"
          _ -> false
        end
      _ -> false
    end)
    %{eligible: Map.new(eligible), suppressed: Map.new(suppressed)}
  end

  def views(si, replayed) when is_map(si) and is_list(replayed) do
    original = List.wrap(Map.get(si, :sentence_signatures))
    if length(replayed) > 64 or length(original) > 64 do
      %{status: :signature_budget_exceeded, hypotheses: []}
    else
      hypotheses = replayed |> Enum.filter(&(&1 in original)) |> Enum.uniq()
        |> Enum.map(&view(si, &1))
      %{status: :evaluated, hypotheses: hypotheses, original_candidates_retained?: true,
        factual_authority?: false}
    end
  end

  defp view(si, %{id: id, source: :core_syntax, span: span, roles: roles,
         required_features: required}) when is_map(roles) and is_map(required) do
    constraints = required |> Enum.sort_by(&elem(&1, 0)) |> Enum.flat_map(fn {role, features} ->
      index = Map.get(roles, role)
      positions = List.wrap(features) |> Enum.flat_map(&Map.get(@features, &1, [])) |> Enum.uniq()
      if is_integer(index) and positions != [], do: [slot(si, role, index, positions)], else: []
    end)
    %{signature: id, span: span, constraints: constraints, status: :structural_hypothesis}
  end
  defp view(_, _), do: %{status: :unsupported_signature, constraints: []}

  defp slot(si, role, index, positions) do
    token = Enum.find(List.wrap(Map.get(si, :tokens)), fn t ->
      Map.get(t, :index) == index and Map.get(t, :n, 1) == 1
    end)
    surface = if is_map(token), do: Map.get(token, :phrase)
    buckets = Map.get(si, :sense_candidates) || %{}
    records = Map.get(buckets, index) || Map.get(buckets, Integer.to_string(index)) || []
    base = %{role: role, token_index: index, allowed_pos: positions}
    if is_binary(surface) and is_list(records) and length(records) <= 256 do
      ids = records |> Enum.map(&Safe.get(&1, :id)) |> Enum.filter(&is_binary/1) |> Enum.uniq()
      %{eligible: eligible, suppressed: suppressed} = partition(Map.new(ids, &{&1, nil}), surface, positions)
      Map.merge(base, %{status: if(map_size(eligible) > 0, do: :compatible, else: :no_candidate),
        eligible_ids: Map.keys(eligible) |> Enum.sort(),
        suppressed_ids: Map.keys(suppressed) |> Enum.sort()})
    else
      Map.put(base, :status, :candidate_budget_or_missing_surface)
    end
  end
end
