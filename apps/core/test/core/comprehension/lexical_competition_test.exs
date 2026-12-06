defmodule Core.Comprehension.LexicalCompetitionTest do
  use ExUnit.Case, async: true
  alias Brain.LIFG.CompetitionMetrics, as: M
  alias Core.Comprehension.Summary

  test "a selected tied content sense remains uncertain, not missing or understood" do
    report = M.measure([{"bat|noun|1", 0.5}, {"bat|noun|2", 0.5}])
    summary = Summary.build(%{tokens: [%{index: 0, phrase: "bat"}],
      semantic_choices: [%{id: "bat|noun|1", lemma: "bat", token_index: 0,
        score: 0.5, lexical_competition: report}]})
    assert summary.uncertain == ["bat"]
    assert summary.unresolved == []
    assert summary.selected_lexical_candidates == []
    assert summary.understood == []
    assert [%{status: :tied, exact_sense_status: :unresolved}] = summary.lexical_uncertainty
  end

  test "a pruning singleton cannot become a strong content selection just by scoring 1.0" do
    report = M.measure([{"flies|verb|1", 1.0}], structurally_pruned?: true)
    summary = Summary.build(%{semantic_choices: [%{id: "flies|verb|1", lemma: "flies",
      token_index: 0, score: 1.0, lexical_competition: report}]})
    assert summary.uncertain == ["flies"]
    assert summary.selected_lexical_candidates == []
    assert summary.understood == []
    assert summary.stats.unresolved_lexical_competitions == 1
  end

  test "function-word POS-mass handling remains independent of exact-sense ties" do
    probs = %{"the|determiner|1" => 0.5, "the|determiner|2" => 0.5}
    report = M.measure(Map.to_list(probs))
    summary = Summary.build(%{semantic_choices: [%{id: "the|determiner|1", lemma: "the",
      token_index: 0, score: 0.5, candidate_probs: probs, lexical_competition: report}]})
    assert summary.stats.weak == 0
    assert [%{status: :tied}] = summary.lexical_uncertainty
    assert summary.understood == []
  end
end
