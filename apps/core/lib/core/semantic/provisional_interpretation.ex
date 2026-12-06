defmodule Core.Semantic.ProvisionalInterpretation do
  @moduledoc """
  Read-only hypotheses about bounded questions, fragments and speaker reports.
  Never verifies a sense, binds a referent, asserts a location, or writes memory.
  """
  alias Core.Pipeline.Trace
  alias Core.Semantic.LexicalWitness

  @lexeme ~r/\A[\p{L}][\p{L}\p{M}'-]{0,39}\z/u

  @spec attach(map()) :: map()
  def attach(%{} = si) do
    hypothesis = detect(si)
    si
    |> Map.put(:provisional_interpretation, hypothesis)
    |> Trace.append(:provisional_interpretation,
      decision: if(is_map(hypothesis), do: :provisional, else: :abstained),
      reason: :bounded_original_surface,
      meta: if(is_map(hypothesis), do: %{
        operation: hypothesis.operation,
        target: hypothesis.target.lemma, factual_authority?: false
      }, else: %{}))
  end
  def attach(other), do: other

  @spec detect(map()) :: map() | nil
  def detect(%{} = si) do
    # A broader sentence composer may produce a structural reading for a
    # wh-gap question before we can bind its omitted spatial participant.
    # Keep the sentence-signature hypothesis available in that case: it is
    # explicitly provisional and still requires a grounded event lookup.
    case spatial_gap_question(si) do
      nil ->
        if established?(Map.get(si, :sentence_meaning)) do
          nil
        else
          containment_statement(si) || lexical_gap_statement(si) ||
            case original_words(si) do
            {:ok, ["where", "is", article, noun]}
            when article in ["the", "a", "an"] ->
              make(si, :locate_entity, :question, noun, "#{article} #{noun}",
                :location, [:wh_location, :copula, :nominal_surface],
                [:referent_binding, :location])

            {:ok, ["where", "is", "the", modifier, noun]} ->
              if nominal_description?(si, [modifier, noun]) do
                make(si, :locate_entity, :question, modifier <> " " <> noun,
                  "the " <> modifier <> " " <> noun, :location,
                  [:wh_location, :copula, :attested_nominal_roles],
                  [:referent_binding, :location])
                |> put_in([:target, :lexical_evidence], :noun_pos_attested)
              end

            {:ok, ["what", "is", article, noun]}
            when article in ["a", "an"] ->
              make(si, :define_concept, :question, noun, "#{article} #{noun}",
                :definition, [:wh_definition, :copula, :indefinite_nominal_surface],
                [:concept_grounding])

            {:ok, [word]} ->
              make(si, :ambiguous_topic, :fragment, word, word, nil,
                [:isolated_lexical_surface], [:speech_act, :requested_information])

            _ -> nil
          end
        end

      hypothesis ->
        hypothesis
    end
  end
  def detect(_), do: nil

  # A report describes the speaker's words. Dictionary POS witnesses support
  # the grammatical slots even when competing senses prevent a lexical winner.
  defp containment_statement(%{sentence: text, experience_origin: :user_turn,
                               source: source} = si) when source in [:prod, :user] do
    with true <- Core.Semantic.AssertionBoundary.admissible?(text, :spatial_v1),
         {:ok, words} <- original_words(si, 8),
         {[article | subject_words], ["is", "in", det | description]} <-
           Enum.split_while(words, &(&1 != "is")),
         true <- article in ~w(the a an) and det in ~w(the a an),
         true <- nominal_description?(si, subject_words),
         true <- nominal_description?(si, description) do
      subject = Enum.join(subject_words, " ")
      subject_surface = article <> " " <> subject
      frame = make(si, :report_location, :statement, subject, subject_surface, nil,
        [:original_surface, :attested_nominal_roles, :copular_containment],
        [:referent_binding, :independent_verification])
        |> put_in([:target, :lexical_evidence], :noun_pos_attested)

      Map.put(frame, :reported_location, %{
        subject: subject, subject_surface: subject_surface, relation: :in,
        container: Enum.join([det | description], " "), source: :speaker_report,
        source_turn_sha256: :crypto.hash(:sha256, text) |> Base.encode16(case: :lower),
        factual_authority?: false
      })
    else
      _ -> nil
    end
  end
  defp containment_statement(_), do: nil

  defp nominal_description?(si, [noun]),
    do: LexicalWitness.attested_pos?(si, noun, "noun")
  defp nominal_description?(si, [modifier, noun]),
    do: LexicalWitness.attested_pos?(si, modifier, "adjective") and
      LexicalWitness.attested_pos?(si, noun, "noun")
  defp nominal_description?(_, _), do: false

  # Recompose a *missing role*, not a lexical sense or an event. Three
  # independent layers must agree on the original utterance: a fingerprinted
  # syntax signature, LIFG unresolved-role competition and ATL's audited
  # observation. Replaying the ATL admission function also checks that a
  # genuine lexical winner has not already filled the missing slot.
  @gap_roles %{
    subject_determiner: 0, subject_head: 1, auxiliary: 2,
    predicate: 3, preposition: 4, location_determiner: 5,
    location_head: 6
  }

  defp lexical_gap_statement(si) do
    sentence = Map.get(si, :sentence)
    slate = Map.get(si, :atl_slate)

    with true <- is_binary(sentence) and byte_size(sentence) <= 180,
         %{
           winners: winners,
           unresolved_grammar: [%{
             token_index: 3, role: :predicate, status: :unresolved,
             source: :lifg_role_competition,
             construction: :progressive_lexical_gap_candidate,
             lexical_pos_verified?: false,
             exact_dictionary_sense_verified?: false,
             event_occurrence_verified?: false, factual_authority?: false
           } = observation]
         } <- slate,
         true <- is_list(winners),
         %{unresolved_grammar: [^observation]} <-
           Brain.ATL.UnresolvedGrammar.attach(si, slate),
         [%{source_span_sha256: digest}] <-
           Enum.filter(List.wrap(Map.get(si, :sentence_signatures)), fn
             %{id: :progressive_lexical_gap_candidate, source: :core_syntax,
               span: {0, 6}, roles: roles} -> roles == @gap_roles
             _ -> false
           end),
         true <- is_binary(digest) and byte_size(digest) == 64,
         {:ok, [det, actor, "is", predicate, position, loc_det, landmark]} <-
           full_original_words(si),
         true <- det in ~w(a an the) and loc_det in ~w(a an the),
         true <- position in ~w(on in under beside above below),
         ^digest <-
           (:crypto.hash(:sha256,
             Enum.join([det, actor, "is", predicate, position, loc_det, landmark], " "))
           |> Base.encode16(case: :lower)) do
      %{
        version: 1,
        kind: :unresolved_progressive_predicate,
        status: :provisional,
        speech_act: :statement,
        operation: :clarify_unresolved_predicate,
        target: %{
          lemma: predicate, surface: predicate,
          lexical_evidence: :unresolved,
          referent_status: :not_applicable
        },
        participants: %{
          actor: %{surface: det <> " " <> actor, referent_status: :unresolved},
          predicate: %{surface: predicate, grammatical_role: :candidate,
                       lexical_sense_verified?: false},
          location: %{relation: position, surface: loc_det <> " " <> landmark,
                      event_location_verified?: false}
        },
        requested_relation: :predicate_meaning,
        evidence: [:original_surface_fingerprint, :core_syntax_gap,
                   :lifg_unresolved_role, :atl_unresolved_grammar],
        missing: [:speaker_clarification, :lexical_predicate_sense,
                  :referent_binding, :event_occurrence],
        source_span_sha256: digest,
        speaker_clarification_confirmed?: false,
        event_occurrence_verified?: false,
        factual_authority?: false,
        source: :revalidated_grammar_gap,
        original_sentence: sentence
      }
    else
      _ -> nil
    end
  end

  # A seven-token exact source alignment is required; n-grams, shadow
  # tokens, omitted words or a changed surface cannot establish this frame.
  defp full_original_words(si) do
    sentence = Map.get(si, :sentence)
    tokens = Map.get(si, :tokens)

    with true <- is_binary(sentence) and is_list(tokens),
         word_tokens <-
           Enum.filter(tokens, fn
             %{} = t -> Map.get(t, :n, 1) == 1 and
               Map.get(t, :kind) not in [:punct, "punct"]
             _ -> false
           end)
           |> Enum.sort_by(&Map.get(&1, :index, -1)),
         true <- Enum.map(word_tokens, &Map.get(&1, :index)) == Enum.to_list(0..6),
         words <- Enum.map(word_tokens, &normalize(Map.get(&1, :phrase))),
         true <- Enum.all?(words, &(is_binary(&1) and Regex.match?(@lexeme, &1))),
         true <- String.downcase(String.trim(sentence)) == Enum.join(words, " ") <> "." do
      {:ok, words}
    else
      _ -> :error
    end
  end

  # A V1 hypothesis for a WH question whose requested participant is omitted
  # from a verb-particle construction. The signature supplies grammatical
  # roles; the discourse reference remains a tentative antecedent candidate.
  defp spatial_gap_question(si) do
    signatures = List.wrap(Map.get(si, :sentence_signatures))
    reference = Map.get(si, :discourse_reference)
    words = surface_words(Map.get(si, :sentence))

    Enum.find_value(signatures, fn
      %{id: :verb_particle_construction, source: :core_syntax,
        roles: %{verb: 3, particle: 4}, evidence: evidence}
      when is_list(evidence) ->
        with true <- :adjacent_particle in evidence,
             ["what", "is", "it", predicate, position] <- words,
             true <- Regex.match?(@lexeme, predicate),
             true <- position in ["on", "in", "under", "beside", "above", "below"] do
          antecedent =
            case reference do
              %{source: :recent_user_turn, antecedent: name} when is_binary(name) -> name
              _ -> nil
            end

          %{
            version: 1,
            status: :provisional,
            speech_act: :question,
            operation: :retrieve_spatial_participant,
            target: %{lemma: "it", surface: "it",
              referent_status: if(antecedent, do: :contextual_candidate, else: :unresolved),
              antecedent: antecedent},
            requested_relation: :spatial_location,
            predicate: predicate,
            position: position,
            evidence: [:original_surface, :verb_particle_sentence_signature],
            missing: [:event_grounding] ++ if(antecedent, do: [], else: [:referent_binding]),
            factual_authority?: false,
            source: :sentence_signature_v1,
            original_sentence: Map.get(si, :sentence)
          }
        else
          _ -> nil
        end

      _ ->
        nil
    end)
  end

  defp surface_words(sentence) when is_binary(sentence) and byte_size(sentence) <= 180 do
    words =
      sentence
      |> String.trim()
      |> String.replace(~r/[?!.]+\z/u, "")
      |> String.trim()
      |> String.downcase()
      |> String.split(~r/\s+/u, trim: true)

    if length(words) == 5 and Enum.all?(words, &Regex.match?(@lexeme, &1)),
      do: words,
      else: []
  end

  defp surface_words(_), do: []

  @spec verified(map()) :: {:ok, map()} | :not_applicable
  def verified(%{} = si) do
    hypothesis = Map.get(si, :provisional_interpretation)
    if is_map(hypothesis) and hypothesis == detect(si) and
         hypothesis.status == :provisional and
         hypothesis.factual_authority? == false do
      {:ok, hypothesis}
    else
      :not_applicable
    end
  end
  def verified(_), do: :not_applicable

  defp established?(%{status: status})
       when status in [:structurally_interpreted, :verified, :factually_verified],
       do: true
  defp established?(_), do: false

  defp make(si, operation, speech_act, lemma, surface, requested, evidence, missing) do
    %{
      version: 1, status: :provisional, speech_act: speech_act,
      operation: operation,
      target: %{lemma: lemma, surface: surface, referent_status: :unresolved,
        lexical_evidence: noun_witness(si, lemma)},
      requested_relation: requested, evidence: evidence, missing: missing,
      factual_authority?: false, source: :original_surface,
      original_sentence: Map.get(si, :sentence)
    }
  end

  defp noun_witness(si, lemma) do
    found? =
      si
      |> Map.get(:active_cells, [])
      |> List.wrap()
      |> Enum.any?(fn
        %{} = cell ->
          norm = Map.get(cell, :norm) || Map.get(cell, "norm")
          pos = Map.get(cell, :pos) || Map.get(cell, "pos")
          id = Map.get(cell, :id) || Map.get(cell, "id")
          is_binary(norm) and String.downcase(norm) == lemma and
            pos in ["noun", :noun] and is_binary(id) and
            String.starts_with?(id, lemma <> "|noun|")
        _ -> false
      end)
    if found?, do: :noun_pos_attested, else: :not_verified
  end

  defp original_words(si, limit \\ 5) do
    sentence = Map.get(si, :sentence)
    tokens = Map.get(si, :tokens)
    if is_binary(sentence) and byte_size(sentence) <= 180 and
         is_list(tokens) and tokens != [] do
      base =
        tokens
        |> Enum.filter(fn t ->
          is_map(t) and Map.get(t, :n, 1) == 1 and
            Map.get(t, :kind) not in [:punct, "punct"]
        end)
        |> Enum.sort_by(&Map.get(&1, :index, -1))
      indexes = Enum.map(base, &Map.get(&1, :index))
      words = Enum.map(base, &normalize(Map.get(&1, :phrase)))
      surface =
        sentence
        |> String.trim()
        |> String.replace(~r/[?!.]+\z/u, "")
        |> String.trim()
        |> String.downcase()
        |> String.split(~r/\s+/u, trim: true)
      if length(words) in 1..limit and
           indexes == Enum.to_list(0..(length(words) - 1)) and
           words == surface and
           Enum.all?(words, &(is_binary(&1) and Regex.match?(@lexeme, &1))) do
        {:ok, words}
      else
        :error
      end
    else
      :error
    end
  end

  defp normalize(s) when is_binary(s) do
    s |> String.downcase() |> String.trim()
      |> String.replace(~r/^\p{P}+|\p{P}+\z/u, "")
  end
  defp normalize(_), do: nil
end
