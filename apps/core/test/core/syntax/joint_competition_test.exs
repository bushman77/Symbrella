defmodule Core.Syntax.JointCompetitionTest do
  use ExUnit.Case, async: true

  alias Core.Syntax.{Signatures, RoleCompetition, SentenceCompetition}
  alias Core.MWE.Decisions
  alias Core.SemanticInput
  alias Brain.LIFG.{ContextFit, GrammarEvidence}

  defp cell(word, pos, tags \\ [], definition \\ "") do
    %{id: word <> "|" <> pos <> "|1", norm: word, pos: pos,
      semantic_atoms: tags, definition: definition}
  end

  defp fixture(words, cells, choices, units \\ []) do
    %SemanticInput{sentence: Enum.join(words, " ") <> ".", source: :test, intent: :statement,
      tokens: Enum.with_index(words, fn word, index -> %{index: index, phrase: word, n: 1} end),
      active_cells: cells, lifg_choices: choices, mwe_lexicon: units}
    |> Signatures.attach()
    |> RoleCompetition.attach()
    |> SentenceCompetition.attach()
  end

  defp choice(index, word, pos, score \\ 0.9) do
    %{token_index: index, lemma: word, id: word <> "|" <> pos <> "|1", pos: pos, score: score}
  end

  defp bat_cells(predicate, definition, tags) do
    [cell("the", "determiner"), cell("bat", "noun", [], "Any flying mammal."),
      cell("bat", "verb", [], "To flit from place to place."),
      cell(predicate, "verb", tags, definition), cell(predicate, "noun"),
      cell("through", "preposition"), cell("cave", "noun")]
  end

  @present ~w(tag:form-of tag:indicative tag:present tag:singular tag:third-person)
  @past ~w(tag:form-of tag:past)

  test "a noun MWE cannot absorb the finite subject and predicate; genuine noun phrase remains eligible" do
    unit = %{source: :db_lexicon, span: {1, 2}, phrase: "bat flies", size: 2,
      senses: [%{id: "bat flies|noun|1", pos: "noun"}]}
    phrase = %{source: :mwe_lexicon, id: "bat flies|noun|1", pos: "noun",
      phrase: "bat flies", token_span: {1, 2}, score: 1.0}
    cells = bat_cells("flies", "third-person singular simple present indicative of fly", @present)
    words = [choice(0, "the", "determiner"), choice(1, "bat", "noun"),
      choice(2, "flies", "verb"), choice(3, "through", "preposition"),
      choice(4, "the", "determiner"), choice(5, "cave", "noun")]

    si = fixture(~w(the bat flies through the cave), cells, words, [unit])
    assert %{id: :finite_pp_clause, roles: %{subject_head: 1, predicate: 2}} =
      Signatures.finite_pp_clause(si)
    assert %{pos: "verb", status: :supported} = si.role_competition.roles[2]
    assert SentenceCompetition.reject_phrase?(si, {1, 2})
    out = Decisions.attach(%{si | mwe_choices: [phrase]})
    assert out.semantic_choices == words
    assert out.mwe_choices == [phrase]
    assert out.mwe_lexicon == [unit]

    # An unresolved role or a lexical unit with a verb alternative is not
    # enough to suppress the entire span.
    disputed = put_in(si.role_competition.roles[2].status, :unresolved)
      |> SentenceCompetition.attach()
    refute SentenceCompetition.reject_phrase?(disputed, {1, 2})
    mixed = %{unit | senses: unit.senses ++ [%{id: "bat flies|verb|1", pos: "verb"}]}
    refute SentenceCompetition.reject_phrase?(
      SentenceCompetition.attach(%{si | mwe_lexicon: [mixed]}), {1, 2})

    nominal = fixture(~w(the bat flies swarm through the cave),
      cells ++ [cell("swarm", "verb")], [], [unit])
    refute SentenceCompetition.reject_phrase?(nominal, {1, 2})
    assert Enum.any?(Decisions.attach(%{nominal | mwe_choices: [phrase]}).semantic_choices,
      &(&1.id == phrase.id))
  end

  test "dictionary-attested finite morphology supports a verb and a separate subject" do
    for {predicate, tags, definition} <- [
      {"flew", @past, "simple past of fly"},
      {"flies", @present, "third-person singular simple present indicative of fly"}
    ] do
      si = fixture(["the", "bat", predicate, "through", "the", "cave"],
        bat_cells(predicate, definition, tags), [])
      assert %{status: :supported, pos: "noun"} = si.role_competition.roles[1]
      assert %{status: :supported, pos: "verb"} = si.role_competition.roles[2]
      assert %{status: :supported, pos: "preposition"} = si.role_competition.roles[3]

      noun = predicate <> "|noun|1"
      verb = predicate <> "|verb|1"
      assert %{^noun => 0.2, ^verb => boosted} =
        GrammarEvidence.apply_role_competition(%{noun => 0.2, verb => 0.2},
          GrammarEvidence.prepare(si), 2)
      assert boosted > 0.2

      assert %{1 => %{root: "fly", source: :dictionary_finite_form_of} = evidence} =
        ContextFit.predicate_morphology(si)
      animal = %{definition: "Any flying mammal."}
      wrong = %{definition: "A wooden sporting implement."}
      a = ContextFit.explain(si.sentence, "bat", animal, predicate_morphology: evidence)
      b = ContextFit.explain(si.sentence, "bat", wrong, predicate_morphology: evidence)
      assert a.score > b.score
      assert a.predicate_morphology.matched_form == "flying"
    end
  end

  test "article alternatives cannot manufacture a finite PP out of a transitive clause" do
    cells = [cell("the", "determiner"), cell("the", "preposition"),
      cell("light", "noun"), cell("filled", "verb", @past, "simple past of fill"),
      cell("room", "noun")]
    si = fixture(~w(the light filled the room), cells, [])
    assert Signatures.finite_pp_clause(si) == nil
    refute Enum.any?(si.sentence_signatures, &(&1.id == :finite_pp_clause))
    assert ContextFit.predicate_morphology(si) == %{}
  end

  test "morphology accepts a compatible independently supported predicate basis" do
    si = fixture(~w(the bat flew through the cave),
      bat_cells("flew", "(form-of, past) simple past of fly", @past), [])
    predicate = si.role_competition.roles[2]
    roles = Map.put(si.role_competition.roles, 2, %{predicate | basis: :finite_past_svo_predicate, span: {2, 2}})
    si = %{si | role_competition: %{si.role_competition | roles: roles}}
    assert %{1 => %{root: "fly"}} = ContextFit.predicate_morphology(si)
  end

  test "no finite witness means no new clause, MWE rejection or morphological cue" do
    si = fixture(~w(the bat flies through the cave),
      bat_cells("flies", "", []), [])
    assert Signatures.finite_pp_clause(si) == nil
    assert ContextFit.predicate_morphology(si) == %{}
    refute SentenceCompetition.reject_phrase?(si, {1, 2})
  end

  test "a high-scoring noun predicate cannot conceal an unresolved finite clause" do
    cells = [cell("the", "determiner"), cell("bat", "noun"),
      cell("sleeps", "noun"), cell("sleeps", "verb", @present,
        "third-person singular simple present indicative of sleep"),
      cell("during", "preposition"), cell("day", "noun")]
    words = [choice(0, "the", "determiner"), choice(1, "bat", "noun"),
      choice(2, "sleeps", "noun"), choice(3, "during", "preposition"),
      choice(4, "the", "determiner"), choice(5, "day", "noun")]
    si = fixture(~w(the bat sleeps during the day), cells, words)
      |> Decisions.attach()
    report = Core.Comprehension.Summary.build(si)
    assert report.degraded?
    assert :unresolved_finite_clause_roles in report.reasons

    old = "sleeps|noun|1"
    new = "sleeps|verb|1"
    raw = Enum.map(si.lifg_choices, fn
      %{token_index: 2} = c -> Map.put(c, :candidate_probs, %{old => 0.55, new => 0.45})
      c -> c
    end)

    corrected = %{si | lifg_choices: raw, semantic_choices: raw,
      sense_candidates: %{2 => [
        %{id: old, lemma: "sleeps", pos: "noun", definition: "Plural of sleep."},
        %{id: new, lemma: "sleeps", pos: "verb", definition: "Present indicative of sleep."}
      ]}}
      |> Core.LIFG.RelationalFeedback.attach()

    assert Enum.any?(corrected.lifg_choices, &(&1.token_index == 2 and &1.id == new))
    assert Enum.any?(corrected.semantic_choices, &(&1.token_index == 2 and &1.id == new))
    assert corrected.lifg_feedback.applied?
    refute :unresolved_finite_clause_roles in Core.Comprehension.Summary.build(corrected).reasons
  end
end
