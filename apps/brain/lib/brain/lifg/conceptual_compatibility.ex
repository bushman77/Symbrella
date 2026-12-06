defmodule Brain.LIFG.ConceptualCompatibility do
  @moduledoc """
  Pure bounded candidate-pair competition for replayed adjective–noun edges.
  All eligible pairs use immutable lexical priors; no selected neighbor
  meaning serves as evidence. Missing evidence is neutral, not contradiction.
  """
  alias Brain.Utils.Safe
  alias Brain.LIFG.SignatureFilter
  @max_edges 16
  @max_pairs 4096
  @max_senses 64
  @max_original_senses 256
  @lambda 0.45
  @min_gap 0.05
  @stop MapSet.new(~w(the and for with from that this which when where what
    into upon about than also used using having being have has had are was
    were been can may not any all some more most other such one two very
    usually often sometimes relating related pertaining referring
    something someone somebody anything person people things thing
    sense meaning term word form type kind sort part group
    countable uncountable figurative figuratively literal literally
    slang derogatory archaic obsolete informal formal plural singular
    adjective noun verb adverb transitive intransitive example
    covered covering made making consisting containing
    characterized characteristic possessing showing))

  def evaluate(si, edges, opts \\ [])
  def evaluate(%{} = si, edges, opts) when is_list(edges) and is_list(opts) do
    base = %{status: :evaluated, source: :dictionary_candidate_pair_evidence,
      relation: :modifier_head, lambda: @lambda, pair_budget: @max_pairs,
      pairs_evaluated: 0, edges: [], decisions: [],
      exact_sense_verified?: false, factual_authority?: false}
    cond do
      not Keyword.get(opts, :conceptual?, true) -> %{base | status: :disabled}
      edges == [] -> %{base | status: :no_replayed_edges}
      length(edges) > @max_edges -> %{base | status: :edge_budget_exceeded}
      true ->
        counts = edges |> Enum.flat_map(fn e -> [e.modifier, e.head] end) |> Enum.frequencies()
        {reports, used} =
          Enum.map_reduce(edges, 0, fn edge, used ->
            if Map.get(counts, edge.modifier) != 1 or Map.get(counts, edge.head) != 1 do
              {Map.merge(edge, %{status: :overlapping_edges, decisions: []}), used}
            else
              evaluate_edge(si, edge, used)
            end
          end)
        %{base | edges: reports, pairs_evaluated: used,
          decisions: Enum.flat_map(reports, & &1.decisions)}
    end
  end
  def evaluate(_, _, _), do: %{status: :invalid_input, edges: [], decisions: [], pairs_evaluated: 0}

  defp evaluate_edge(si, edge, used) do
    base = Map.merge(edge, %{decisions: [], exact_sense_verified?: false, factual_authority?: false})
    with {:ok, left} <- slate(si, edge.modifier, "adjective"),
         {:ok, right} <- slate(si, edge.head, "noun") do
      count = length(left.rows) * length(right.rows)
      if used + count > @max_pairs do
        {Map.put(base, :status, :pair_budget_exceeded), used}
      else
        pairs = for a <- left.rows, b <- right.rows do
          evidence = compatibility(a, b)
          prior = :math.log(a.prior) + :math.log(b.prior)
          %{modifier_id: a.id, head_id: b.id, lexical_log_prior: prior,
            relational_support: evidence.support, evidence: evidence,
            joint_score: prior + @lambda * evidence.support}
        end
        ranked = Enum.sort_by(pairs, &{-&1.joint_score, &1.modifier_id, &1.head_id})
        best = hd(ranked)
        current = Enum.find(ranked, &(&1.modifier_id == left.selected and &1.head_id == right.selected))
        second = Enum.at(ranked, 1)
        gap = if second, do: best.joint_score - second.joint_score, else: nil
        cohort = partial_cohort(ranked, edge)
        status = cond do
          best.relational_support <= 0 -> :no_positive_evidence
          second == nil -> :no_competition
          gap < @min_gap -> :joint_tie_or_weak_margin
          best.modifier_id == left.selected and best.head_id == right.selected -> :supported_existing_pair
          best.joint_score - current.joint_score < @min_gap -> :insufficient_joint_gain
          best.relational_support <= current.relational_support -> :no_relational_gain
          best.evidence.typed_bridge? and best.evidence.shared_definition_terms == [] ->
            :category_only_evidence
          true -> :revision_proposed
        end
        decisions = if status == :revision_proposed do
          [decision(left, best.modifier_id, edge, best), decision(right, best.head_id, edge, best)]
          |> Enum.reject(&is_nil/1)
        else
          []
        end
        {Map.merge(base, %{status: status, pair_count: count, joint_gap: gap,
          lexical_priors: %{modifier: left.priors, head: right.priors},
          current_pair: current, preferred_pair: best, competing_hypotheses: Enum.take(ranked, 8),
          conceptual_cohort: cohort,
          signature_filter: %{modifier: left.filter, head: right.filter},
          decisions: decisions}), used + count}
      end
    else
      {:error, reason} -> {Map.put(base, :status, reason), used}
    end
  end

  # A near-tie between compatible physical senses can support a group.
  # Compare maxima, not summed sense mass. Unknown outside evidence is
  # not a contradiction; no new exact sense winner is assigned here.
  defp partial_cohort([best | _] = ranked, edge) do
    {near, outside} = Enum.split_while(ranked, &(best.joint_score - &1.joint_score < @min_gap))
    heads = near |> Enum.map(& &1.head_id) |> Enum.uniq() |> Enum.sort()
    modifiers = near |> Enum.map(& &1.modifier_id) |> Enum.uniq() |> Enum.sort()
    competitor = List.first(outside)
    if length(heads) in 2..@max_senses and length(modifiers) == 1 and
         is_map(competitor) and best.joint_score - competitor.joint_score >= @min_gap and
         Enum.all?(near, fn pair ->
           pair.evidence.typed_bridge? and pair.evidence.entity_type == :physical_entity and
             pair.evidence.property == :material_property and
             pair.relational_support > competitor.relational_support
         end) do
      %{status: :provisionally_supported, relation: :modifier_head, span: edge.span,
        modifier_index: edge.modifier, head_index: edge.head,
        modifier_id: hd(modifiers), supported_head_ids: heads,
        category: :physical_entity, property: :material_property,
        category_margin: best.joint_score - competitor.joint_score,
        witness_pairs: Enum.map(near, &Map.take(&1, [:modifier_id, :head_id, :evidence])),
        outside_head_id: competitor.head_id, outside_evidence_status: :not_established,
        exact_sense_status: :unresolved, factual_authority?: false}
    end
  end

  defp slate(si, index, pos) do
    word = Enum.find(List.wrap(Map.get(si, :tokens)), &(Map.get(&1, :index) == index and Map.get(&1, :n, 1) == 1))
    raw = Enum.find(List.wrap(Map.get(si, :lifg_choices)), &(Map.get(&1, :token_index) == index))
    canon = Enum.find(List.wrap(Map.get(si, :semantic_choices)), &(Map.get(&1, :token_index) == index))
    probs = if is_map(raw), do: Map.get(raw, :candidate_probs)
    buckets = Map.get(si, :sense_candidates) || %{}
    bucket = Map.get(buckets, index) || Map.get(buckets, Integer.to_string(index)) || []
    surface = if is_map(word), do: Map.get(word, :phrase)
    selected = if is_map(raw), do: Map.get(raw, :id)
    cond do
      not is_binary(surface) or not is_binary(selected) or not is_map(canon) or
          Map.get(canon, :id) != selected or Map.get(canon, :kind) == :mwe ->
        {:error, :noncanonical_or_missing_word}
      not is_map(probs) or map_size(probs) not in 1..@max_original_senses or
          not Enum.all?(probs, fn {id, p} -> is_binary(id) and is_number(p) and p > 0 and p <= 1 end) or
          abs(Enum.sum(Map.values(probs)) - 1.0) >= 0.005 or not Map.has_key?(probs, selected) ->
        {:error, :missing_complete_priors}
      not is_list(bucket) or length(bucket) > @max_original_senses ->
        {:error, :candidate_budget_or_missing_records}
      true ->
        records = Map.new(Enum.filter(bucket, &is_map/1), &{Safe.get(&1, :id), &1})
        prefix = String.downcase(String.trim(surface)) <> "|" <> pos <> "|"
        filtered = SignatureFilter.partition(probs, surface, [pos])
        eligible = filtered.eligible
        if map_size(eligible) > @max_senses or not String.starts_with?(selected, prefix) or
             not Enum.all?(Map.keys(probs), &Map.has_key?(records, &1)) or
             not Enum.any?(eligible, fn {id, _} -> id == selected end) do
          {:error, :incomplete_or_incompatible_slate}
        else
          rows = Enum.map(eligible, fn {id, prior} -> extract(Map.fetch!(records, id), id, prior) end)
          {:ok, %{index: index, selected: selected, priors: probs, rows: rows,
            filter: %{eligible_ids: Map.keys(eligible) |> Enum.sort(),
              suppressed_ids: Map.keys(filtered.suppressed) |> Enum.sort(),
              original_distribution_retained?: true}}}
        end
    end
  end

  defp extract(candidate, id, prior) do
    gloss = Safe.get(candidate, :definition)
    raw = if is_binary(gloss), do: String.slice(gloss, 0, 1200), else: ""
    label = case Regex.run(~r/\A\s*(?:\([^)]{1,160}\)\s*)+/u, raw) do
      [prefix] -> String.downcase(prefix)
      _ -> ""
    end
    tags = Safe.get(candidate, :semantic_atoms, []) |> List.wrap()
    text = String.downcase(raw) |> String.replace(~r/\A\s*(?:\([^)]{1,160}\)\s*)+/u, "")
    literal? = not Regex.match?(~r/\b(?:figurative(?:ly)?|metaphorical|alt-of|form-of|abbreviation|initialism|acronym)\b/u, label <> " " <> text) and
      not Enum.any?(tags, &(&1 in ~w(tag:figuratively tag:figurative tag:form-of tag:alt-of tag:abbreviation tag:initialism tag:acronym)))
    # Conservative abstention on contrast/negation, not a polarity parser.
    overlap_text =
      if Regex.match?(~r/\b(?:not|without|rather than|as opposed to|in contrast to|unlike|instead of)\b/u, text),
        do: "", else: text
    words = Regex.scan(~r/\p{L}+/u, overlap_text) |> Enum.map(&hd/1)
    terms = words |> Enum.reject(&(String.length(&1) < 4 or MapSet.member?(@stop, &1)))
      |> Enum.uniq() |> Enum.take(32) |> MapSet.new()
    # Generic explicit definition patterns, not a word-to-answer lookup.
    property = cond do
      Regex.match?(~r/\A(?:covered|coated|filled|overgrown)\s+(?:with|by)\b/u, text) -> :material_property
      Regex.match?(~r/\A(?:made|composed|constructed)\s+of\b/u, text) -> :material_property
      true -> nil
    end
    entity = cond do
      Regex.match?(~r/\A(?:an?\s+|the\s+)?(?:(?:large|small|open|flat|natural|physical)\s+){0,2}(?:area|piece|tract|extent|stretch|expanse|surface)\s+of\s+(?:land|ground|earth|water)\b/u, text) -> :physical_entity
      Regex.match?(~r/\A(?:an?\s+|the\s+)?(?:(?:large|small|physical|solid|natural)\s+){0,2}(?:object|container|surface|land|ground|building|material|substance|plant|animal|mammal|device|tool|structure)\b/u, text) -> :physical_entity
      true -> nil
    end
    %{id: id, prior: prior, terms: terms, property: property, entity: entity,
      literal?: literal?, definition_excerpt: String.slice(raw, 0, 220)}
  end

  defp compatibility(a, b) do
    shared = MapSet.intersection(a.terms, b.terms) |> MapSet.to_list() |> Enum.sort()
    typed = a.literal? and b.literal? and a.property == :material_property and b.entity == :physical_entity
    support = cond do
      typed and shared != [] -> 1.0
      typed -> 0.65
      shared != [] and a.literal? and b.literal? -> 0.35
      true -> 0.0
    end
    %{support: support, shared_definition_terms: shared,
      property: a.property, entity_type: b.entity, typed_bridge?: typed,
      modifier_definition: a.definition_excerpt, head_definition: b.definition_excerpt,
      source: :dictionary_definitions, factual_authority?: false}
  end

  defp decision(slate, id, edge, best) do
    if id != slate.selected do
      %{kind: :conceptual_pair_revision, token_index: slate.index,
        selected_id: slate.selected, proposed_id: id, revision?: true,
        posterior: slate.priors, probability_kind: :unchanged_lexical_prior,
        reason: :discriminating_joint_dictionary_evidence, adjustments: [],
        pair_indices: [edge.modifier, edge.head], joint_score: best.joint_score,
        exact_sense_verified?: false}
    end
  end
end
