defmodule Brain.LIFG.CompetitionMetricsStage1Test do
  use ExUnit.Case, async: true

  test "Stage1 measures the complete distribution even if emitted scores are top2" do
    rows = for i <- 1..3, do: %{id: "bank|noun|#{i}", lemma: "bank",
      pos: "noun", definition: Enum.at(["Financial institution", "River edge", "Embankment"], i - 1),
      activation: 0.5}
    si = %{sentence: "bank", tokens: [%{index: 0, phrase: "bank", n: 1, mw: false, span: {0, 4}}],
      sense_candidates: %{0 => rows}}
    assert {:ok, %{choices: [choice]}} =
      Brain.LIFG.Stage1.run(si, scores: :top2, preserve_sense_candidates: true)
    assert choice.lexical_competition.candidate_count == 3
    assert choice.lexical_competition.source == :stage1_uncapped_softmax
    assert map_size(choice.scores) == 2
    refute choice.lexical_competition.exact_sense_verified?
  end
end
