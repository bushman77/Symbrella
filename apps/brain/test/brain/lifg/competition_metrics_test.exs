defmodule Brain.LIFG.CompetitionMetricsTest do
  use ExUnit.Case, async: true
  alias Brain.LIFG.CompetitionMetrics, as: M

  test "equal scores remain unresolved before and after pruning" do
    for n <- [2, 25, 33] do
      rows = for i <- 1..n, do: {"bat|noun|#{i}", 1.0 / n}
      report = M.measure(rows, structurally_pruned?: n == 25)
      assert report.status == :tied
      assert report.tied_count == n
      assert report.absolute_margin == 0.0
      assert report.relative_margin == 0.0
      assert_in_delta report.normalized_entropy, 1.0, 1.0e-9
      assert report.exact_sense_status == :unresolved
      assert length(report.tied_candidate_ids) == min(n, 16)
      refute report.exact_sense_verified?
    end
  end

  test "relative gap is invariant under elimination of equally weighted other rivals" do
    for n <- [4, 25] do
      total = n + 1
      rows = [{"a", 2 / total} | for(i <- 1..(n - 1), do: {"b#{i}", 1 / total})]
      report = M.measure(rows)
      assert report.status == :separated
      assert_in_delta report.relative_margin, 0.5, 1.0e-10
      assert_in_delta report.absolute_margin, 1 / total, 1.0e-10
      assert report.exact_sense_status == :not_verified
    end
  end

  test "singletons have no runner-up or normalized entropy, and pruning does not verify meaning" do
    report = M.measure([{"flies|verb|1", 1.0}], structurally_pruned?: true)
    assert report.status == :pruned_singleton
    assert report.normalized_entropy == nil
    assert report.absolute_margin == nil
    assert report.relative_margin == nil
    assert report.exact_sense_status == :unresolved
    refute report.factual_authority?
    assert M.measure([{"flies|verb|1", 1.0}]).status == :singleton
  end

  test "near ties are unresolved without rounding the measured gap" do
    report = M.measure([{"z", 0.5000002}, {"a", 0.4999998}])
    assert report.status == :tied
    assert report.absolute_margin > 0.0
    assert report.absolute_margin < report.tie_epsilon
    assert report.top_id == "z"
    exact = M.measure([{"z", 0.5}, {"a", 0.5}])
    assert exact.top_id == "z"
    refute M.for_choice(%{id: "z", lexical_competition: exact}).selected_differs_from_ranked_top?
    concentrated = M.measure([{"z", 1.0}, {"a", 0.0}])
    assert concentrated.normalized_entropy == 0.0
    assert concentrated.exact_sense_status == :not_verified
  end

  test "truncated, malformed and duplicated distributions abstain" do
    for rows <- [[], [{"a", 0.1}, {"b", 0.1}], [{"a", 0.5}, {"a", 0.5}],
      [{"a", 1.2}, {"b", -0.2}], [{"a", nil}]] do
      report = M.measure(rows)
      assert report.status == :distribution_unavailable
      assert report.exact_sense_status == :unresolved
    end
  end

  test "a downstream tie-break or revision does not become a new distribution" do
    report = M.measure([{"a", 0.8}, {"b", 0.2}])
    choice = %{id: "b", lexical_competition: report}
    current = M.for_choice(choice)
    assert current.selected_id == "b"
    assert current.top_id == "a"
    assert current.selected_differs_from_ranked_top?
    assert current.exact_sense_status == :unresolved
    assert current.absolute_margin == report.absolute_margin
    assert M.unresolved?(choice)
    refute M.unresolved?(%{id: "a", lexical_competition: report})
    assert M.unresolved?(%{id: "a", lexical_competition: report, relational_feedback_uncertain?: true})
    assert M.for_choice(%{id: "a"}) == nil
  end
end
