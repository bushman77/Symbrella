defmodule Core.LIFG.PredicateCompetitionTest do
  use ExUnit.Case, async: true
  alias Brain.LIFG.{CompetitionMetrics, ContextFit}
  alias Core.LIFG.RelationalFeedback
  alias Core.SemanticInput

  defp fixture(predicate, roots, definitions \\ ["Any flying mammal.", "A sporting implement."]) do
    words = ["the", "bat", predicate, "through", "the", "cave"]
    subject_cells = Enum.with_index(definitions, 1) |> Enum.map(fn {definition, i} ->
      %{id: "bat|noun|#{i}", norm: "bat", pos: "noun", definition: definition}
    end)
    predicate_cells = Enum.with_index(roots, 1) |> Enum.map(fn {root, i} ->
      %{id: "#{predicate}|verb|#{i}", norm: predicate, pos: "verb",
        semantic_atoms: ["tag:form-of", "tag:past"], definition: "(form-of, past) simple past of #{root}"}
    end)
    cells = [%{id: "the|determiner|1", norm: "the", pos: "determiner"},
      %{id: "through|preposition|1", norm: "through", pos: "preposition"},
      %{id: "cave|noun|1", norm: "cave", pos: "noun"}] ++ subject_cells ++ predicate_cells
    buckets = %{0 => [Enum.at(cells, 0)], 1 => subject_cells, 2 => predicate_cells,
      3 => [Enum.at(cells, 1)], 4 => [Enum.at(cells, 0)], 5 => [Enum.at(cells, 2)]}
    choices = Enum.map(0..5, fn index ->
      rows = Map.fetch!(buckets, index)
      ranked = Enum.reverse(rows) |> Enum.map(&{&1.id, 1.0 / length(rows)})
      [{selected, p} | _] = ranked
      %{token_index: index, id: selected, lemma: Enum.at(words, index), score: p,
        candidate_probs: Map.new(ranked), lexical_competition: CompetitionMetrics.measure(ranked)}
    end)
    %SemanticInput{sentence: Enum.join(words, " ") <> ".", source: :test, intent: :statement,
      tokens: Enum.with_index(words, fn word, index -> %{index: index, phrase: word, n: 1} end),
      active_cells: cells, sense_candidates: buckets, lifg_choices: choices, semantic_choices: choices}
    |> Core.Syntax.Signatures.attach()
    |> Core.Syntax.RoleCompetition.attach()
    |> Core.Brain.ATL.ingest([])
  end

  test "ambiguous attested finite roots compete jointly without selecting a root in isolation" do
    si = fixture("flew", ["fly", "flee"])
    assert ContextFit.predicate_morphology(si) == %{}
    assert [%{status: :ambiguous_root_alternatives, root_count: 2}] =
      ContextFit.predicate_morphology_audit(si)
    observed = RelationalFeedback.attach(si, apply?: false)
    assert observed.semantic_choices == si.semantic_choices
    report = observed.lifg_feedback.predicate_competition
    assert report.status == :revision_proposed
    assert report.pairs_evaluated == 4
    assert [%{preferred_pair: %{subject_id: "bat|noun|1", predicate_id: "flew|verb|1",
      root_matches: [%{root: "fly", matched_form: "flying"}]}}] = report.edges
    assert length(report.decisions) == 2
    out = RelationalFeedback.attach(si)
    assert Enum.any?(out.semantic_choices, &(&1.id == "bat|noun|1"))
    assert Enum.any?(out.semantic_choices, &(&1.id == "flew|verb|1"))
    assert length(out.lifg_feedback.applied_revisions) == 2
    assert Enum.find(out.lifg_choices, &(&1.token_index == 1)).relational_feedback_uncertain?
    assert out.sense_candidates == si.sense_candidates
  end

  test "equal positive evidence, negated glosses, disabled mode, and absent replay abstain" do
    tied = fixture("flew", ["fly"], ["A flying mammal.", "A flying device."])
    assert RelationalFeedback.attach(tied).lifg_feedback.predicate_competition.status ==
      :joint_tie_or_weak_margin
    negative = fixture("flew", ["fly"], ["An object not capable of flying.", "A sporting implement."])
    assert RelationalFeedback.attach(negative).lifg_feedback.predicate_competition.status ==
      :no_positive_evidence
    si = fixture("flew", ["fly", "flee"])
    disabled = RelationalFeedback.attach(si, predicate_competition?: false)
    assert disabled.lifg_feedback.predicate_competition.status == :disabled
    assert disabled.semantic_choices == si.semantic_choices
    stale = RelationalFeedback.attach(%{si | active_cells: []})
    assert stale.lifg_feedback.predicate_competition.status == :no_replayed_subject_predicate_edge
  end

  test "an already available scalar root cue is not used for a second boost" do
    si = fixture("flew", ["fly"])
    assert %{1 => %{root: "fly"}} = ContextFit.predicate_morphology(si)
    out = RelationalFeedback.attach(si)
    assert out.lifg_feedback.predicate_competition.status == :scalar_cue_already_available
    assert out.lifg_feedback.predicate_competition.decisions == []
  end

  test "a canonical phrase covering the subject prevents word-pair revision" do
    si = fixture("flew", ["fly", "flee"])
    canonical = List.replace_at(si.semantic_choices, 1,
      %{token_index: 1, id: "bat flew|phrase|1", kind: :mwe, token_span: {1, 2}})
      |> Enum.reject(&(&1.token_index == 2))
    out = RelationalFeedback.attach(%{si | semantic_choices: canonical})
    assert out.lifg_feedback.predicate_competition.status == :missing_canonical_atl_word
    assert out.lifg_feedback.predicate_competition.decisions == []
  end
end
