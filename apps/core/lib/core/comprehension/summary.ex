defmodule Core.Comprehension.Summary do
  @moduledoc """
  Builds a compact, prompt-facing summary with separate evidence levels.

  * `:recognized_topics` — intent/keyword/topic-syntax anchors, not word senses.
  * `:selected_lexical_candidates` — high-scoring LIFG lexical selections;
    those scores alone do not verify a meaning.
  * `:understood` — only independently dictionary-verified lexical constructions.
  * `:uncertain` — weak/fallback decisions and unresolved content.
  * `:degraded?` and `:reasons` retain the existing evidence-quality warnings.
  """

  @summary_limit 6
  @weak_score 0.5
  # P-028: a function word's comprehension depends on its grammatical POS,
  # not on which of many near-identical same-POS dictionary senses won.
  @function_pos_mass_floor 0.6
  @function_pos ~w(interjection pronoun determiner auxiliary preposition conjunction particle)
  @pos_family %{
    "pron" => "pronoun", "det" => "determiner", "article" => "determiner",
    "aux" => "auxiliary", "modal" => "auxiliary", "prep" => "preposition",
    "conj" => "conjunction", "interj" => "interjection", "greeting" => "interjection"
  }
  @weak_rate_threshold 0.45
  @fallback_rate_threshold 0.35

  @low_info_terms MapSet.new(~w(
    a an the and or to of in on for with at by beside near through is are was were be been being
    i you he she it we they me him her us them my your his its our their this
    that these those have has had do does did tell say ask about
  ))

  @spec attach(map(), keyword()) :: map()
  def attach(si, opts \\ [])

  def attach(%{} = si, opts) when is_list(opts) do
    summary = build(si, opts)

    si
    |> Map.put(:comprehension, summary)
    |> Core.Pipeline.Trace.append(
      :comprehension,
      decision: if(summary.degraded?, do: :degraded, else: :ok),
      reason: :semantic_summary,
      scores: %{
        confidence: summary.confidence,
        degraded: if(summary.degraded?, do: 1.0, else: 0.0),
        understood: length(summary.understood) / @summary_limit,
        uncertain: length(summary.uncertain) / @summary_limit
      },
      meta: summary
    )
  end

  def attach(si, _opts), do: si

  @spec build(map(), keyword()) :: map()
  def build(si, opts \\ [])

  def build(%{} = si, _opts) do
    intent = Map.get(si, :intent) || Map.get(si, "intent") || :unknown
    confidence = clamp01(Map.get(si, :confidence) || Map.get(si, "confidence") || 0.0)
    keyword = normalize_term(Map.get(si, :keyword) || Map.get(si, "keyword"))
    sentence = normalize_sentence(Map.get(si, :sentence) || Map.get(si, "sentence"))
    choices = resolved_choices(si)
    tokens = List.wrap(Map.get(si, :tokens) || Map.get(si, "tokens") || [])
    lexical_meanings = verified_lexical_meanings(si)
    syntactic_relations = syntactic_possessives(si, tokens)
    sentence_meaning =
      case Map.get(si, :sentence_meaning) || Map.get(si, "sentence_meaning") do
        %{} = meaning -> meaning
        _ -> nil
      end

    sentence_definition =
      case sentence_meaning do
        %{definition: text} when is_binary(text) -> text
        _ -> nil
      end

    provisional =
      case Core.Semantic.ProvisionalInterpretation.verified(si) do
        {:ok, frame} -> frame
        _ -> nil
      end

    provisional_topics =
      case provisional do
        %{target: %{lemma: lemma}} when is_binary(lemma) -> [lemma]
        _ -> []
      end

    {strong, weak, stats} = split_choice_terms(choices)
    unresolved = unresolved_content_terms(tokens, choices)
    # Unresolved sense competition is distinct from absent lexical coverage.
    # Preserve the existing function-word POS-mass policy.
    lexical_uncertainty = choices
      |> Enum.flat_map(fn choice ->
        case Brain.LIFG.CompetitionMetrics.for_choice(choice) do
          %{exact_sense_status: :unresolved} = report ->
            [Map.merge(Map.take(report, [:status, :candidate_count, :absolute_margin,
              :relative_margin, :normalized_entropy, :tied_count, :selected_id,
              :exact_sense_status, :structurally_pruned?, :selected_differs_from_ranked_top?]),
              %{term: choice_term(choice), token_index: choice_token_index(choice),
                factual_authority?: false})]
          _ -> []
        end
      end)

    recognized_topics =
      []
      |> maybe_add_keyword(keyword, intent)
      |> Kernel.++(intent_anchors(intent, sentence))
      |> Kernel.++(sentence_topic_anchors(sentence_meaning))
      |> Kernel.++(provisional_topics)
      |> clean_terms()
      |> Enum.take(@summary_limit)

    # A selected sense and an observed topic are not proof of lexical
    # understanding. Only the independently verified lexical constructions
    # contribute to the :understood field.
    understood =
      lexical_meanings
      |> Enum.map(& &1.phrase)
      |> clean_terms()
      |> Enum.take(@summary_limit)

    selected_lexical_candidates =
      strong
      |> clean_terms()
      |> Enum.reject(&(&1 in understood))
      |> Enum.take(@summary_limit)

    lexical_parts =
      lexical_meanings
      |> Enum.flat_map(fn %{phrase: phrase} -> String.split(phrase, " ", trim: true) end)
      |> MapSet.new()

    uncertain =
      weak
      |> Kernel.++(unresolved)
      |> clean_terms()
      |> Enum.reject(&(&1 in understood or MapSet.member?(lexical_parts, &1)))
      |> Enum.take(@summary_limit)

    stats = stats
      |> Map.put(:unresolved_content, length(unresolved))
      |> Map.put(:unresolved_lexical_competitions, length(lexical_uncertainty))
    reasons = degradation_reasons(stats, choices)
      |> maybe_reason(finite_clause_conflict?(si, choices), :unresolved_finite_clause_roles)
    degraded? = reasons != []

    # A plural reference is licensed by the immediately preceding same-session
    # WM comprehension frame. It identifies referents, not verified facts.
    active_referents =
      case Map.get(si, :discourse_reference) do
        %{source: :wm_comprehension, antecedents: entities} when is_list(entities) ->
          entities |> Enum.filter(&is_binary/1) |> Enum.take(@summary_limit)

        _ ->
          []
      end

    %{
      version: 2,
      intent: intent,
      confidence: confidence,
      keyword: blank_to_nil(keyword),
      recognized_topics: recognized_topics,
      provisional_topics: provisional_topics,
      provisional_interpretation: provisional,
      active_referents: active_referents,
      selected_lexical_candidates: selected_lexical_candidates,
      lexical_uncertainty: Enum.take(lexical_uncertainty, @summary_limit),
      understood: understood,
      lexical_meanings: lexical_meanings,
      syntactic_relations: syntactic_relations,
      sentence_meaning: sentence_meaning,
      lifg_feedback: Map.get(si, :lifg_feedback),
      sentence_definition: sentence_definition,
      sentence_proposition: if(is_map(sentence_meaning),
        do: Map.get(sentence_meaning, :proposition), else: nil),
      uncertain: uncertain,
      unresolved: unresolved,
      degraded?: degraded?,
      reasons: reasons,
      stats: stats
    }
  end

  def build(_si, _opts), do: empty_summary()

  # Preserve a purely grammatical genitive relationship separately from
  # grounded lexical meaning. The surface owner may have NO dictionary sense,
  # as with "Japan's"; do not assign it an ID, include it in understood, or
  # override degradation just because syntax found an apostrophe-s.
  defp syntactic_possessives(si, tokens) do
    indexed =
      tokens
      |> Enum.with_index()
      |> Map.new(fn {token, fallback} -> {token_index(token, fallback), token_term(token)} end)

    si
    |> Map.get(:sentence_signatures, [])
    |> List.wrap()
    |> Enum.flat_map(fn
      %{id: :possessive_noun_phrase,
        span: {first, last},
        roles: %{possessor: possessor, head: head},
        surface_possessor: owner}
      when is_integer(first) and is_integer(last) and
           is_integer(possessor) and is_integer(head) and
           is_binary(owner) and last >= first and
           last - first <= 3 ->
        head_surface = Map.get(indexed, head, "")

        nominal_surface =
          (possessor + 1)..last
          |> Enum.map(&Map.get(indexed, &1, ""))
          |> Enum.reject(&(&1 == ""))
          |> Enum.join(" ")

        if head_surface != "" and nominal_surface != "" do
          [%{
            type: :genitive_nominal_modifier,
            span: {first, last},
            possessor: owner,
            nominal: nominal_surface,
            head: head_surface,
            grounding_status: :unverified,
            source: :sentence_signature
          }]
        else
          []
        end

      _ ->
        []
    end)
    |> Enum.take(4)
  end

  # A phrase is an understood *lexical meaning* only when a real dictionary
  # sense has been verified and there was discriminating contextual evidence.
  # This never upgrades raw LIFG unigram score estimates or invents a sense.
  defp verified_lexical_meanings(si) do
    si
    |> Map.get(:lexical_constructions, [])
    |> List.wrap()
    |> Enum.filter(fn
      %{dictionary_verified?: true, id: id, phrase: phrase, definition: definition,
        context_score: score}
      when is_binary(id) and is_binary(phrase) and is_binary(definition) and
             is_number(score) and score >= 0.12 ->
        true

      _ ->
        false
    end)
    |> Enum.map(&Map.take(&1, [:id, :phrase, :definition, :context_score, :source,
                               :object_index, :constituent_indices]))
    |> Enum.take(4)
  end

  # A lexical phrase winner replaces covered words only in this derived view.
  defp resolved_choices(si) do
    case Map.get(si, :semantic_choices) || Map.get(si, "semantic_choices") do
      choices when is_list(choices) -> choices
      _ -> List.wrap(Map.get(si, :lifg_choices) || Map.get(si, "lifg_choices") || [])
    end
  end

  defp split_choice_terms(choices) do
    total = length(choices)

    Enum.reduce(choices, {[], [], %{total: total, weak: 0, fallback: 0}}, fn choice,
                                                                             {strong, weak, stats} ->
      term = choice_term(choice)
      score = choice_score(choice)
      fallback? = fallback_choice?(choice)
      # A near-tie reselected by ATL feedback remains lexically uncertain.
      # Do not turn a 0.50-ish posterior into a strong meaning claim.
      relational_weak? =
        is_map(choice) and Map.get(choice, :relational_feedback_uncertain?, false) == true

      synaptic_weak? = is_map(choice) and
      Map.get(choice, :synaptic_feedback_uncertain?, false) == true

    weak? =
      sense_weak?(choice, score) or fallback? or relational_weak? or synaptic_weak?

      stats =
        stats
        |> Map.update!(:weak, &if(weak?, do: &1 + 1, else: &1))
        |> Map.update!(:fallback, &if(fallback?, do: &1 + 1, else: &1))

      cond do
        term == "" ->
          {strong, weak, stats}

        weak? ->
          {strong, [term | weak], stats}

        true ->
          {[term | strong], weak, stats}
      end
    end)
    |> then(fn {strong, weak, stats} ->
      stats =
        stats
        |> Map.put(:weak_rate, rate(stats.weak, total))
        |> Map.put(:fallback_rate, rate(stats.fallback, total))

      {Enum.reverse(strong), Enum.reverse(weak), stats}
    end)
  end

  # High lexical scores cannot hide a missing independently supported
  # subject or finite predicate. A verb MWE anchored at the predicate is
  # allowed; a noun MWE absorbing the predicate is not.
  defp finite_clause_conflict?(si, choices) do
    case Map.get(si, :role_competition) do
      %{source: :core_syntax_and_attested_dictionary_pos, roles: roles} when is_map(roles) ->
        Enum.any?(roles, fn
          {index, %{status: :supported, basis: :complete_finite_pp_clause,
            role: kind, pos: pos}} when kind in [:subject_head, :predicate] ->
            not Enum.any?(choices, fn choice ->
              Map.get(choice, :token_index) == index and
                case String.split(Map.get(choice, :id) || "", "|", parts: 3) do
                  [_, ^pos, _] -> true
                  _ -> false
                end
            end)
          _ -> false
        end)
      _ -> false
    end
  end

  defp degradation_reasons(%{total: 0}, _choices), do: [:no_lifg_choices]

  defp degradation_reasons(stats, _choices) do
    []
    |> maybe_reason(stats.fallback_rate >= @fallback_rate_threshold, :fallback_rate_high)
    |> maybe_reason(stats.weak_rate >= @weak_rate_threshold, :weak_decision_rate_high)
    |> maybe_reason(Map.get(stats, :unresolved_content, 0) > 0, :unresolved_content_tokens)
  end

  # The topic phrase comes from a resolved grammatical sentence frame. Its
  # surface can be recognized without making its dictionary sense verified.
  defp sentence_topic_anchors(%{
         status: :structurally_interpreted,
         roles: %{topic: %{surface: topic}}
       }) when is_binary(topic), do: [topic]

  defp sentence_topic_anchors(_), do: []

  defp maybe_add_keyword(acc, "", _intent), do: acc
  defp maybe_add_keyword(acc, _keyword, :unknown), do: acc
  defp maybe_add_keyword(acc, keyword, _intent), do: acc ++ [keyword]

  defp intent_anchors(:illicit_request, sentence) do
    []
    |> maybe_anchor(acquisition_drug_request?(sentence), "buy drugs")
    |> maybe_anchor(Regex.match?(~r/\bdrugs?\b/u, sentence), "drugs")
    |> maybe_anchor(
      Regex.match?(~r/\b(wasted|high|stoned|intoxicated)\b/u, sentence),
      "intoxication"
    )
  end

  defp intent_anchors(intent, sentence) when intent in [:ask, :question, :command, :explain] do
    []
    |> maybe_anchor(Regex.match?(~r/\bworking memory|wm\b/u, sentence), "working memory")
    |> maybe_anchor(Regex.match?(~r/\blifg\b/u, sentence), "lifg")
    |> maybe_anchor(Regex.match?(~r/\bpmtg\b/u, sentence), "pmtg")
    |> maybe_anchor(Regex.match?(~r/\bhippocampus\b/u, sentence), "hippocampus")
  end

  defp intent_anchors(_intent, _sentence), do: []

  defp maybe_anchor(acc, true, anchor), do: acc ++ [anchor]
  defp maybe_anchor(acc, false, _anchor), do: acc

  defp acquisition_drug_request?(sentence) do
    Regex.match?(~r/\b(buy|get|score|find|order|source)\b.{0,80}\bdrugs?\b/u, sentence)
  end

  defp maybe_reason(reasons, true, reason), do: reasons ++ [reason]
  defp maybe_reason(reasons, false, _reason), do: reasons

  defp choice_term(choice) when is_map(choice) do
    choice
    |> map_get(:lemma)
    |> case do
      nil -> choice |> map_get(:id) |> lemma_from_id()
      term -> term
    end
    |> normalize_term()
  end

  defp choice_term(_), do: ""

  defp choice_score(choice) when is_map(choice) do
    choice
    |> map_get(:score)
    |> case do
      n when is_number(n) -> clamp01(n)
      _ -> 0.0
    end
  end

  defp choice_score(_), do: 0.0

  # Content words keep the strict sense-level rule. A closed-class/function
  # choice is weak only when its chosen POS does not dominate the full
  # Stage1 posterior (`:candidate_probs`, summed over same-POS candidates).
  # Without a usable posterior the sense-level rule applies unchanged.
  defp sense_weak?(choice, score) do
    case function_pos_mass(choice) do
      mass when is_number(mass) -> mass < @function_pos_mass_floor
      _ -> score < @weak_score or Brain.LIFG.CompetitionMetrics.unresolved?(choice)
    end
  end

  @doc false
  def function_pos_mass(choice) when is_map(choice) do
    id = map_get(choice, :id) || map_get(choice, :chosen_id)
    pos = pos_family(map_get(choice, :pos) || id_pos(id))
    probs = map_get(choice, :candidate_probs) || map_get(choice, :scores)

    with true <- pos in @function_pos,
         %{} <- probs,
         true <- map_size(probs) > 0 do
      probs
      |> Enum.reduce(0.0, fn
        {cid, p}, acc when is_number(p) ->
          if pos_family(id_pos(cid)) == pos, do: acc + p, else: acc

        _, acc ->
          acc
      end)
      |> clamp01()
    else
      _ -> nil
    end
  end

  def function_pos_mass(_), do: nil

  defp id_pos(id) when is_binary(id) do
    case String.split(id, "|") do
      [_lemma, pos | _] -> pos
      _ -> nil
    end
  end

  defp id_pos(_), do: nil

  defp pos_family(pos) when is_binary(pos) do
    down = String.downcase(pos)
    Map.get(@pos_family, down, down)
  end

  defp pos_family(pos) when is_atom(pos) and not is_nil(pos),
    do: pos |> Atom.to_string() |> pos_family()

  defp pos_family(_), do: nil

  defp fallback_choice?(choice) when is_map(choice) do
    id = map_get(choice, :id) || map_get(choice, :chosen_id)
    is_binary(id) and String.contains?(id, "|fallback")
  end

  defp fallback_choice?(_), do: false

  defp unresolved_content_terms(tokens, choices) when is_list(tokens) and is_list(choices) do
    chosen_indices =
      choices
      |> Enum.flat_map(&choice_covered_indices/1)
      |> MapSet.new()

    tokens
    |> Enum.with_index()
    |> Enum.reject(fn {token, fallback_idx} ->
      token_index = token_index(token, fallback_idx)
      MapSet.member?(chosen_indices, token_index)
    end)
    |> Enum.map(fn {token, _fallback_idx} -> token_term(token) end)
    |> clean_terms()
  end

  defp unresolved_content_terms(_tokens, _choices), do: []

  defp choice_covered_indices(%{} = choice) do
    case map_get(choice, :token_span) do
      {first, last} when is_integer(first) and is_integer(last) and
                         first >= 0 and last >= first ->
        Enum.to_list(first..last)

      _ ->
        case choice_token_index(choice) do
          nil -> []
          index -> [index]
        end
    end
  end

  defp choice_covered_indices(_), do: []

  defp choice_token_index(choice) when is_map(choice) do
    choice
    |> map_get(:token_index)
    |> integer_or_nil()
  end

  defp choice_token_index(_), do: nil

  defp token_index(token, fallback_idx) when is_map(token) do
    token
    |> map_get(:token_index)
    |> case do
      nil -> map_get(token, :index)
      value -> value
    end
    |> integer_or_nil()
    |> case do
      nil -> fallback_idx
      index -> index
    end
  end

  defp token_index(_token, fallback_idx), do: fallback_idx

  defp token_term(token) when is_map(token) do
    token
    |> map_get(:norm)
    |> case do
      nil -> map_get(token, :phrase)
      term -> term
    end
    |> normalize_term()
  end

  defp token_term(token) when is_binary(token), do: normalize_term(token)
  defp token_term(_), do: ""

  defp integer_or_nil(value) when is_integer(value) and value >= 0, do: value

  defp integer_or_nil(value) when is_binary(value) do
    case Integer.parse(String.trim(value)) do
      {index, _rest} when index >= 0 -> index
      _ -> nil
    end
  end

  defp integer_or_nil(_), do: nil

  defp clean_terms(terms) do
    terms
    |> Enum.map(&normalize_term/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.reject(&low_info_term?/1)
    |> Enum.uniq()
  end

  defp low_info_term?(term) do
    down = String.downcase(term)
    MapSet.member?(@low_info_terms, down)
  end

  defp normalize_term(nil), do: ""

  defp normalize_term(term) when is_binary(term) do
    term
    |> String.downcase()
    |> String.replace(~r/^\p{P}+|\p{P}+$/u, "")
    |> String.replace(~r/\s+/u, " ")
    |> String.trim()
  end

  defp normalize_term(term), do: term |> to_string() |> normalize_term()

  defp normalize_sentence(nil), do: ""

  defp normalize_sentence(sentence) do
    sentence
    |> to_string()
    |> String.downcase()
    |> String.replace(~r/[^\p{L}\p{N}\s]/u, " ")
    |> String.replace(~r/\s+/u, " ")
    |> String.trim()
  end

  defp lemma_from_id(id) when is_binary(id) do
    id
    |> String.split("|", parts: 2)
    |> List.first()
  end

  defp lemma_from_id(_), do: nil

  defp map_get(map, key) when is_map(map) and is_atom(key) do
    Map.get(map, key, Map.get(map, Atom.to_string(key)))
  end

  defp rate(_count, 0), do: 0.0
  defp rate(count, total), do: Float.round(count / total, 6)

  defp blank_to_nil(""), do: nil
  defp blank_to_nil(value), do: value

  defp clamp01(n) when is_number(n), do: n |> max(0.0) |> min(1.0)
  defp clamp01(_), do: 0.0

  defp empty_summary do
    %{
      version: 2,
      intent: :unknown,
      confidence: 0.0,
      keyword: nil,
      recognized_topics: [],
      provisional_topics: [],
      provisional_interpretation: nil,
      selected_lexical_candidates: [],
      lexical_uncertainty: [],
      understood: [],
      lexical_meanings: [],
      syntactic_relations: [],
      sentence_meaning: nil,
      lifg_feedback: nil,
      sentence_definition: nil,
      sentence_proposition: nil,
      uncertain: [],
      degraded?: true,
      reasons: [:invalid_input],
      stats: %{total: 0, weak: 0, fallback: 0, weak_rate: 0.0, fallback_rate: 0.0}
    }
  end
end
