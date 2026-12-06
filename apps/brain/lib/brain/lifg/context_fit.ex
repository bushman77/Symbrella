defmodule Brain.LIFG.ContextFit do
  @moduledoc """
  Deterministic candidate-specific semantic context scoring for LIFG.

  ContextFit compares the surrounding sentence context with lexical evidence
  attached to one exact dictionary sense.

  It does not choose a winner and it does not mutate cognitive state.

  Its job is deliberately narrow:

      sentence context + exact-sense evidence -> score in 0.0..1.0

  Evidence currently considered:

    * definition      — strongest signal
    * example         — contextual usage signal
    * synonyms        — supporting semantic signal
    * semantic_atoms  — domain/tag signal
    * gram_function   — weak grammatical signal

  Antonyms are retained in diagnostics but are not currently used as a
  negative score. Co-occurrence with an antonym does not necessarily imply
  that a sense is wrong.

  This module intentionally uses deterministic lexical overlap first.
  Embeddings or learned semantic scoring can later be added as separate
  features without replacing the explicit evidence path.
  """

  alias Brain.Utils.Safe

  @default_weights %{
    definition: 0.58,
    example: 0.18,
    synonyms: 0.12,
    semantic_atoms: 0.08,
    gram_function: 0.04
  }

  # A repeated cue across definition, example and synonyms is still only one
  # independent lexical observation. Prefer the highest-weight source.
  @evidence_priority [:definition, :example, :synonyms, :semantic_atoms, :gram_function]

  # Common grammatical/scaffolding words are poor semantic discriminators.
  #
  # Stage1 already has separate machinery for POS/function-word behavior,
  # so ContextFit should concentrate on semantic content.
  # "about" is a relation marker in topic questions, not discriminating
  # evidence that a particular dictionary sense of "know" is correct.
  @stopwords MapSet.new(~w(
    a about an and are as at be been being but by
    can could did do does for from had has have
    he her hers him his how i if in into is it its
    may me might mine must my nor not of on or our ours
    she should so some than that the their theirs them
    then there these they this those to too us was we
    were what when where which who whom whose why will
    went gone going go
    with would you your yours
  ))

  defp regex_token_re, do: ~r/[\p{L}\p{N}]+(?:['’][\p{L}\p{N}]+)*/u

  @type explanation :: %{
          score: float(),
          context_terms: [String.t()],
          matches: map(),
          unique_matches: map(),
          component_scores: map(),
          contributions: map(),
          weights: map(),
          antonym_matches: [String.t()]
        }

  @doc """
  Return candidate-specific context fit in the range `0.0..1.0`.

  `sentence` is the complete sentence or local textual context.

  `target` is the surface word being disambiguated and is removed from the
  context terms before comparison so that every sense does not receive free
  credit merely for containing the target word.

  `candidate` is the exact-sense candidate map/struct.

  ## Example

      ContextFit.score(
        "I sat on the bank beside the river.",
        "bank",
        candidate
      )
  """
  @spec score(String.t() | nil, String.t() | nil, map(), keyword()) :: float()
  def score(sentence, target, candidate, opts \\ []) do
    explain(sentence, target, candidate, opts).score
  end

  @doc """
  Return the context score plus its deterministic evidence breakdown.

  This is primarily useful for tests, telemetry, and debugging why one sense
  scored above another.
  """
  @spec explain(String.t() | nil, String.t() | nil, map(), keyword()) :: explanation()
  def explain(sentence, target, candidate, opts \\ [])

  def explain(sentence, target, candidate, opts)
      when is_map(candidate) and is_list(opts) do
    context =
      context_terms(sentence, target)
      |> MapSet.union(additional_context_terms(Keyword.get(opts, :extra_context, [])))

    evidence = evidence_terms(candidate)
    weights = effective_weights(opts)

    related_morphology? = Keyword.get(opts, :related_morphology?, false) == true

    matches = %{
      definition: overlap(context, evidence.definition, related_morphology?),
      example: overlap(context, evidence.example, related_morphology?),
      synonyms: overlap(context, evidence.synonyms, related_morphology?),
      semantic_atoms: overlap(context, evidence.semantic_atoms, related_morphology?),
      gram_function: overlap(context, evidence.gram_function, related_morphology?)
    }

    # Deduplicate matched *context terms*, not dictionary fields. A single
    # token such as "new" appearing in a gloss and an example is not two
    # independent contextual observations. Preserve raw matches for audit.
    unique_matches = unique_evidence_matches(matches, weights)

    component_scores =
      Map.new(unique_matches, fn {field, terms} ->
        # Related word-family matches contribute half the incremental evidence
        # of an exact token match, rather than masquerading as exact identity.
        exact_terms =
          context
          |> overlap(Map.fetch!(evidence, field))
          |> Enum.filter(&(&1 in terms))

        exact_strength = overlap_strength(exact_terms)
        total_strength = overlap_strength(terms)

        {field, exact_strength + 0.5 * max(total_strength - exact_strength, 0.0)}
      end)

    # P-031: optional neighbour-gloss context (extended-Lesk style). Terms
    # from other tokens' leading dictionary glosses that are NOT already
    # literal sentence context may add evidence at half the incremental
    # strength of a literal match. Absent/empty option => byte-identical.
    morphology = Keyword.get(opts, :predicate_morphology)
    morphology_cue = morphology_match(morphology, context, evidence, target)
    neighbors = List.wrap(Keyword.get(opts, :neighbor_context, []))
    neighbors = if is_binary(morphology_cue), do: [morphology_cue | neighbors], else: neighbors

    {component_scores, neighbor_gloss_matches} =
      apply_neighbor_context(
        component_scores,
        unique_matches,
        evidence,
        context,
        target,
        weights,
        neighbors
      )

    contributions =
      Map.new(@default_weights, fn {field, _default_weight} ->
        weight = Map.get(weights, field, 0.0)
        component = Map.get(component_scores, field, 0.0)

        {field, weight * component}
      end)

    # Production evidence: only an attested grammatical cue combined with
    # information in THIS candidate's definition can contribute. Never treat
    # a shared topic word as a verified semantic relationship.
    role = Brain.LIFG.DefinitionRoleCompatibility.evaluate(sentence, target, candidate)
    role_bonus = role.bonus

    score =
      contributions
      |> Map.values()
      |> Enum.sum()
      |> Kernel.+(role_bonus)
      |> clamp01()

    %{
      score: round_score(score),
      definition_role: role,
      context_terms: context |> MapSet.to_list() |> Enum.sort(),
      matches: matches,
      unique_matches: unique_matches,
      component_scores: round_map(component_scores),
      contributions: Map.put(round_map(contributions), :definition_role, round_score(role_bonus)),
      weights: weights,
      antonym_matches: overlap(context, evidence.antonyms)
    }
    |> maybe_put_neighbor_matches(neighbor_gloss_matches)
    |> then(fn report ->
      if is_binary(morphology_cue),
        do: Map.put(report, :predicate_morphology, Map.put(morphology, :matched_form, morphology_cue)),
        else: report
    end)
  end

  def explain(_sentence, _target, _candidate, _opts) do
    %{
      score: 0.0,
      context_terms: [],
      definition_role: %{applied?: false, bonus: 0.0, reason: :invalid_input},
      matches: empty_match_map(),
      unique_matches: empty_match_map(),
      component_scores: empty_score_map(),
      contributions: Map.put(empty_score_map(), :definition_role, 0.0),
      weights: @default_weights,
      antonym_matches: []
    }
  end

  @doc """
  Dictionary-attested finite predicate roots, scoped only to the subject
  of a supported complete clause. Never infer a root from spelling alone,
  and never use the selected dictionary winner as its own evidence.
  """
  def predicate_morphology(%{} = si) do
    roles = case Map.get(si, :role_competition) do
      %{source: :core_syntax_and_attested_dictionary_pos, roles: roles} when is_map(roles) -> roles
      _ -> %{}
    end

    Enum.reduce(roles, %{}, fn
      {subject, %{status: :supported, role: :subject_head, pos: "noun",
        basis: :complete_finite_pp_clause, span: span}}, acc ->
        case Map.get(roles, subject + 1) do
          %{status: :supported, pos: "verb", role: :predicate, span: predicate_span} ->
            # Compatible finite-predicate proposals can have different bases.
            if compatible_predicate_span?(span, predicate_span, subject + 1) do
            witnesses = predicate_root_witnesses(si, subject + 1)
            case witnesses |> Enum.map(& &1.root) |> Enum.uniq() do
              [root] ->
                Map.put(acc, subject, %{source: :dictionary_finite_form_of,
                  predicate_index: subject + 1, root: root,
                  sense_ids: witnesses |> Enum.map(& &1.id) |> Enum.uniq() |> Enum.sort()})
              _ -> acc
            end
            else
              acc
            end
          _ -> acc
        end
      _, acc -> acc
    end)
  end

  def predicate_morphology(_), do: %{}

  @doc """
  Preserve all independently attested finite root alternatives. A nonunique
  root must not become a scalar context cue. P-060 can instead compare the
  original subject and predicate candidates jointly.
  """
  def predicate_root_witnesses(si, index) when is_map(si) and is_integer(index) do
    {word, cells} = predicate_records(si, index)
    cells |> Enum.flat_map(&finite_form_roots(&1, word)) |> Enum.uniq()
    |> Enum.sort_by(&{&1.root, &1.id})
  end
  def predicate_root_witnesses(_, _), do: []

  defp predicate_records(si, index) do
    token = Enum.find(List.wrap(Map.get(si, :tokens)), fn t ->
      Map.get(t, :index) == index and Map.get(t, :n, 1) == 1
    end)
    surface = if is_map(token), do: Map.get(token, :phrase)
    word = if is_binary(surface), do: surface |> String.downcase() |> String.trim()
      |> String.replace(~r/^\p{P}+|\p{P}+$/u, "")
    buckets = Map.get(si, :sense_candidates) || %{}
    cells = List.wrap(Map.get(si, :active_cells)) ++
      List.wrap(Map.get(buckets, index) || Map.get(buckets, Integer.to_string(index)))
    if is_binary(word) and word != "" and length(cells) <= 4096 do
      records = Enum.filter(cells, fn cell ->
        id = Safe.get(cell, :id)
        is_binary(id) and String.starts_with?(id, word <> "|verb|")
      end)
      {word, records}
    else
      {word, []}
    end
  end

  defp predicate_record_audit(si, index) do
    {word, records} = predicate_records(si, index)
    records
    |> Enum.map(fn cell ->
      gloss = Safe.get(cell, :definition)
      %{id: Safe.get(cell, :id),
        definition_excerpt: if(is_binary(gloss), do: String.slice(gloss, 0, 240)),
        tags: Safe.get(cell, :semantic_atoms, []) |> List.wrap()
          |> Enum.filter(&(is_binary(&1) and String.starts_with?(&1, "tag:"))) |> Enum.take(16),
        extracted_roots: finite_form_roots(cell, word)}
    end)
    |> Enum.uniq()
    |> Enum.sort_by(&{&1.id, &1.definition_excerpt})
    |> Enum.take(16)
  end

  @doc "Extract finite form-of roots from one exact dictionary record."
  def finite_form_roots(cell, surface) when is_binary(surface) do
    word = surface |> String.downcase() |> String.trim()
      |> String.replace(~r/^\p{P}+|\p{P}+$/u, "")
    finite_root(cell, word)
  end
  def finite_form_roots(_, _), do: []

  @doc "Diagnostic only: show dictionary root witnesses and actual delivery status."
  def predicate_morphology_audit(si) when is_map(si) do
    roles = case Map.get(si, :role_competition) do
      %{source: :core_syntax_and_attested_dictionary_pos, roles: r} when is_map(r) -> r
      _ -> %{}
    end
    roots = predicate_morphology(si)
    List.wrap(Map.get(si, :sentence_signatures))
    |> Enum.filter(&match?(%{id: :finite_pp_clause, source: :core_syntax,
      roles: %{subject_head: _, predicate: _}}, &1))
    |> Enum.take(4)
    |> Enum.map(fn %{span: span, roles: %{subject_head: subject, predicate: predicate}} ->
      witnesses = predicate_root_witnesses(si, predicate)
      alternatives = witnesses |> Enum.map(& &1.root) |> Enum.uniq()
      status = cond do
        Map.has_key?(roots, subject) -> :delivered
        witnesses == [] -> :no_attested_finite_root
        length(alternatives) > 1 -> :ambiguous_root_alternatives
        true -> :role_or_span_gate_not_satisfied
      end
      %{span: span, subject_index: subject, predicate_index: predicate,
        subject_role: Map.get(roles, subject), predicate_role: Map.get(roles, predicate),
        root_witnesses: Enum.take(witnesses, 16), root_count: length(alternatives),
        witness_count: length(witnesses), predicate_records: predicate_record_audit(si, predicate),
        delivered: Map.get(roots, subject), status: status}
    end)
  end
  def predicate_morphology_audit(_), do: []

  defp compatible_predicate_span?({first, last}, {pfirst, plast}, index)
       when is_integer(first) and is_integer(last) and is_integer(pfirst) and
            is_integer(plast) do
    first <= pfirst and pfirst <= index and index <= plast and plast <= last
  end

  defp compatible_predicate_span?(_, _, _), do: false

  defp finite_root(%{} = cell, word) when is_binary(word) do
    id = Safe.get(cell, :id)
    tags = Safe.get(cell, :semantic_atoms, []) |> List.wrap()
    gloss = Safe.get(cell, :definition) || ""
    if is_binary(id) and String.starts_with?(id, word <> "|verb|") and
         not String.ends_with?(id, "|fallback") and is_binary(gloss) do
      label = case Regex.run(~r/\A\s*(?:\([^)]{1,160}\)\s*)+/u, gloss) do
        [prefix] -> prefix
        _ -> ""
      end
      text = String.replace(gloss, ~r/\A\s*(?:\([^)]{1,160}\)\s*)+/u, "") |> String.trim()
      attested? = "tag:form-of" in tags or Regex.match?(~r/\bform-of\b/i, label)
      parsed = if attested?, do: Regex.run(
        ~r/\A(?:simple past(?: tense)?(?: and past participle)?|third-person singular simple present indicative) of (\p{L}+)\s*[.]?\s*$/iu, text)
      case parsed do
        [_, root] -> [%{root: String.downcase(root), id: id}]
        _ -> []
      end
    else
      []
    end
  end

  defp finite_root(_, _), do: []

  # One derived cue maximum, at the existing half-weight neighbour strength.
  # Match the root or a transparent -ing comparison spelling to THIS gloss.
  # Do not count both forms or expand when a literal match already exists.
  defp morphology_match(%{source: :dictionary_finite_form_of, root: root},
         context, evidence, target) when is_binary(root) do
    forms = [root, root <> "ing"] |> Enum.uniq()
    excluded = MapSet.new(raw_tokens(target))
    if Enum.any?(forms, &MapSet.member?(context, &1)) do
      nil
    else
      Enum.find(forms, fn term ->
        String.length(term) >= 3 and not MapSet.member?(excluded, term) and
          MapSet.member?(evidence.definition, term)
      end)
    end
  end

  defp morphology_match(_, _, _, _), do: nil

  @max_neighbor_terms 40

  # P-031b: Wiktionary label/meta vocabulary and generic gloss scaffolding.
  # Audit (COLLAB §21.1) showed these dominated neighbour matches without
  # carrying sense-discriminating meaning. Applied to neighbour terms only;
  # literal sentence evidence is unchanged.
  @gloss_stopwords MapSet.new(~w(
    countable uncountable comparable uncomparable singular plural
    transitive intransitive ambitransitive ergative reflexive
    colloquial informal formal slang dated archaic obsolete rare
    nonstandard dialectal dialect regional figurative figuratively
    literally literal idiomatic idiom humorous derogatory pejorative
    vulgar offensive euphemistic poetic literary technical
    alt alternative form forms spelling variant abbreviation
    initialism acronym clipping contraction diminutive
    surname surnames given name names
    english british american australian canadian
    etc especially usually often sometimes generally typically
    chiefly mainly mostly also used use using common commonly
    something someone somebody anything anyone thing things
    person people one ones another other others
    very most more less same certain simple such kind type sort
    phrase word words sense senses meaning term terms expression
    noun nouns verb verbs adjective adjectives adverb adverbs
    pronoun preposition conjunction determiner article particle
    interjection prefix suffix
    act action state quality condition manner way
    being having making getting doing
    see compare synonym synonyms antonym antonyms
    obsolete regarded referring refers relating related
    first second third
  ))

  defp apply_neighbor_context(component_scores, unique_matches, evidence, context, target, weights, values) do
    neighbor_terms = neighbor_terms(values, context, target)

    if MapSet.size(neighbor_terms) == 0 do
      {component_scores, nil}
    else
      literal_seen =
        unique_matches |> Map.values() |> List.flatten() |> MapSet.new()

      neighbor_matches =
        @evidence_priority
        |> Map.new(fn field ->
          {field,
           neighbor_terms
           |> overlap(Map.fetch!(evidence, field))
           |> Enum.reject(&MapSet.member?(literal_seen, &1))}
        end)
        |> unique_evidence_matches(weights)

      scores =
        Map.new(component_scores, fn {field, literal_component} ->
          literal_terms = Map.get(unique_matches, field, [])
          extra = Map.get(neighbor_matches, field, [])

          gain =
            overlap_strength(literal_terms ++ extra) - overlap_strength(literal_terms)

          {field, min(literal_component + 0.5 * max(gain, 0.0), 1.0)}
        end)

      {scores, neighbor_matches}
    end
  end

  defp neighbor_terms(values, context, target) do
    excluded = MapSet.new(raw_tokens(target))

    values
    |> List.wrap()
    |> Enum.filter(&is_binary/1)
    |> Enum.flat_map(&raw_tokens/1)
    |> reject_stopwords()
    |> Enum.reject(&MapSet.member?(@gloss_stopwords, &1))
    |> Enum.reject(&(String.length(&1) < 3))
    |> Enum.reject(&(MapSet.member?(excluded, &1) or MapSet.member?(context, &1)))
    |> Enum.uniq()
    |> Enum.take(@max_neighbor_terms)
    |> MapSet.new()
  end

  defp maybe_put_neighbor_matches(report, nil), do: report

  defp maybe_put_neighbor_matches(report, matches),
    do: Map.put(report, :neighbor_gloss_matches, matches)

  # Count each lexical context cue at most once across dictionary fields.
  # No extra linguistic evidence is manufactured by this deduplication.
  defp unique_evidence_matches(matches, weights) do
    # If caller overrides weights, do not discard an example match simply
    # because the same term appeared in a zero-weight definition field.
    # Equal-weight fields retain the normal reliability order.
    priority =
      @evidence_priority
      |> Enum.with_index()
      |> Enum.sort_by(fn {field, position} ->
        {-Map.get(weights, field, 0.0), position}
      end)
      |> Enum.map(&elem(&1, 0))

    {_seen, result} =
      Enum.reduce(priority, {MapSet.new(), %{}}, fn field, {seen, acc} ->
        novel =
          matches
          |> Map.get(field, [])
          |> Enum.reject(&MapSet.member?(seen, &1))

        {Enum.reduce(novel, seen, &MapSet.put(&2, &1)), Map.put(acc, field, novel)}
      end)

    result
  end

  # ---------------------------------------------------------------------------
  # Context extraction
  # ---------------------------------------------------------------------------

  defp context_terms(sentence, target) do
    # Keep the full current sentence; syntactically relevant evidence may be
    # more than three words away. DefinitionRoleCompatibility separately
    # requires a bounded grammatical relation before granting role support.
    excluded = MapSet.new(raw_tokens(target))

    sentence
    |> raw_tokens()
    |> reject_stopwords()
    |> Enum.reject(&MapSet.member?(excluded, &1))
    |> MapSet.new()
  end

  # A selected noun object's dictionary gloss may provide type evidence
  # (e.g. "fan" -> "device") absent from the literal sentence. This is
  # opt-in, bounded, and never expands from unselected candidate senses.
  defp additional_context_terms(values) do
    values
    |> List.wrap()
    |> Enum.filter(&is_binary/1)
    |> Enum.take(2)
    |> Enum.flat_map(&raw_tokens/1)
    |> reject_stopwords()
    |> Enum.take(28)
    |> MapSet.new()
  end

  # ---------------------------------------------------------------------------
  # Candidate evidence
  # ---------------------------------------------------------------------------

  defp evidence_terms(candidate) do
    %{
      definition:
        candidate
        |> Safe.get(:definition)
        |> content_terms(),
      example:
        candidate
        |> Safe.get(:example)
        |> content_terms(),
      synonyms:
        candidate
        |> Safe.get(:synonyms, [])
        |> list_content_terms(),
      antonyms:
        candidate
        |> Safe.get(:antonyms, [])
        |> list_content_terms(),
      semantic_atoms:
        candidate
        |> Safe.get(:semantic_atoms, [])
        |> semantic_atom_terms(),
      gram_function:
        candidate
        |> Safe.get(:gram_function, [])
        |> list_content_terms()
    }
  end

  defp content_terms(text) do
    text
    |> raw_tokens()
    |> reject_stopwords()
    |> MapSet.new()
  end

  defp list_content_terms(value) do
    value
    |> Safe.ensure_list()
    |> Enum.flat_map(fn
      v when is_binary(v) -> raw_tokens(v)
      v when is_atom(v) -> raw_tokens(Atom.to_string(v))
      _ -> []
    end)
    |> reject_stopwords()
    |> MapSet.new()
  end

  # Semantic atoms contain both useful domain information and bookkeeping.
  #
  # Useful:
  #   cat:en:hydrology -> hydrology
  #   cat:en:computing -> computing
  #   tag:countable    -> countable
  #
  # Not useful for lexical context:
  #   ety:2
  #   pos_raw:noun
  #   cat:english terms with usage examples
  defp semantic_atom_terms(value) do
    value
    |> Safe.ensure_list()
    |> Enum.flat_map(&semantic_atom_to_terms/1)
    |> reject_stopwords()
    |> MapSet.new()
  end

  defp semantic_atom_to_terms(atom) when is_binary(atom) do
    atom = String.trim(atom)

    cond do
      String.starts_with?(atom, "cat:en:") ->
        atom
        |> String.replace_prefix("cat:en:", "")
        |> raw_tokens()

      String.starts_with?(atom, "domain:") ->
        atom
        |> String.replace_prefix("domain:", "")
        |> raw_tokens()

      String.starts_with?(atom, "topic:") ->
        atom
        |> String.replace_prefix("topic:", "")
        |> raw_tokens()

      String.starts_with?(atom, "tag:") ->
        atom
        |> String.replace_prefix("tag:", "")
        |> raw_tokens()

      true ->
        []
    end
  end

  defp semantic_atom_to_terms(_), do: []

  # ---------------------------------------------------------------------------
  # Matching
  # ---------------------------------------------------------------------------

  defp overlap(context, evidence), do: overlap(context, evidence, false)

  defp overlap(%MapSet{} = context, %MapSet{} = evidence, related_morphology?) do
    evidence
    |> MapSet.to_list()
    |> Enum.filter(fn term ->
      MapSet.member?(context, term) or
        (related_morphology? and
           Enum.any?(context, &related_word_form?(&1, term)))
    end)
    |> Enum.sort()
  end

  # A low-weight lexical bridge for productive word-family variants such as
  # "electronic"/"electrical" or "computer"/"computing".
  # It is opt-in, used by structural dictionary verification only. Similar
  # spelling is evidence, not proof of equivalent word senses.
  defp related_word_form?(a, b) when is_binary(a) and is_binary(b) do
    String.length(a) >= 8 and String.length(b) >= 8 and
      String.slice(a, 0, 6) == String.slice(b, 0, 6) and
      Regex.match?(~r/^\p{L}+$/u, a) and Regex.match?(~r/^\p{L}+$/u, b)
  end

  defp related_word_form?(_, _), do: false

  # A single strong lexical hit should matter.
  #
  # 0 matches -> 0.000
  # 1 match   -> 0.500
  # 2 matches -> 0.750
  # 3 matches -> 0.875
  # 4 matches -> 0.938
  #
  # This deliberately saturates instead of dividing by definition length.
  # Dictionary definitions vary substantially in verbosity; a concise exact
  # cue such as "river" should not be punished because another definition is
  # much longer.
  defp overlap_strength(matches) when is_list(matches) do
    case length(matches) do
      0 ->
        0.0

      n ->
        1.0 - :math.pow(0.5, n)
    end
  end

  # ---------------------------------------------------------------------------
  # Tokenization
  # ---------------------------------------------------------------------------

  defp raw_tokens(text) when is_binary(text) do
    text
    |> String.downcase()
    |> then(&Regex.scan(regex_token_re(), &1))
    |> Enum.map(fn
      [token | _] -> normalize_token(token)
      _ -> ""
    end)
    |> Enum.reject(&(&1 == ""))
  end

  defp raw_tokens(_), do: []

  defp normalize_token(token) when is_binary(token) do
    normalized =
      token
      |> String.trim()
      |> String.replace("’", "'")

    # Lightweight, deterministic English inflection matching. This is
    # lexical *comparison* only: dictionary IDs and original token surfaces
    # are never rewritten. "lights" must match "light" in a sense gloss.
    cond do
      # Genitives such as Japan's are not plurals. For contextual lexical
      # comparison only, recover the base word; leave token surfaces,
      # sentence possession roles, and dictionary sense IDs unchanged.
      String.length(normalized) > 2 and String.ends_with?(normalized, "'s") ->
        String.replace_suffix(normalized, "'s", "")

      String.length(normalized) > 5 and String.ends_with?(normalized, "ies") ->
        String.replace_suffix(normalized, "ies", "y")

      String.length(normalized) > 5 and
          Enum.any?(["sses", "ches", "shes", "xes", "zes"], &String.ends_with?(normalized, &1)) ->
        String.slice(normalized, 0, String.length(normalized) - 2)

      String.length(normalized) > 4 and String.ends_with?(normalized, "s") and
          not String.ends_with?(normalized, "ss") ->
        String.slice(normalized, 0, String.length(normalized) - 1)

      true ->
        normalized
    end
  end

  defp reject_stopwords(terms) do
    Enum.reject(terms, &MapSet.member?(@stopwords, &1))
  end

  # ---------------------------------------------------------------------------
  # Configuration / numeric helpers
  # ---------------------------------------------------------------------------

  defp effective_weights(opts) do
    overrides =
      case Keyword.get(opts, :weights, %{}) do
        %{} = map ->
          map

        list when is_list(list) ->
          Map.new(list)

        _ ->
          %{}
      end

    @default_weights
    |> Map.merge(overrides)
    |> Map.new(fn {field, value} ->
      {field, nonnegative_float(value)}
    end)
    |> normalize_weights()
  end

  defp normalize_weights(weights) do
    total =
      weights
      |> Map.values()
      |> Enum.sum()

    if total > 0.0 do
      Map.new(weights, fn {field, weight} ->
        {field, weight / total}
      end)
    else
      @default_weights
    end
  end

  defp nonnegative_float(v) when is_float(v), do: max(v, 0.0)
  defp nonnegative_float(v) when is_integer(v), do: max(v * 1.0, 0.0)
  defp nonnegative_float(_), do: 0.0

  defp clamp01(v) when is_number(v) do
    v
    |> max(0.0)
    |> min(1.0)
  end

  defp clamp01(_), do: 0.0

  defp round_score(v), do: Float.round(v * 1.0, 6)

  defp round_map(map) do
    Map.new(map, fn {key, value} ->
      {key, round_score(value)}
    end)
  end

  defp empty_match_map do
    %{
      definition: [],
      example: [],
      synonyms: [],
      semantic_atoms: [],
      gram_function: []
    }
  end

  defp empty_score_map do
    %{
      definition: 0.0,
      example: 0.0,
      synonyms: 0.0,
      semantic_atoms: 0.0,
      gram_function: 0.0
    }
  end
end
