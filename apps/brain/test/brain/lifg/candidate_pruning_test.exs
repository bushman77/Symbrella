defmodule Brain.LIFG.CandidatePruningTest do
  use ExUnit.Case, async: true
  alias Brain.LIFG.CandidatePruning

  defp fixture do
    rows = [%{id: "bat|noun|1", definition: "Flying mammal"},
      %{id: "bat|noun|2", definition: "Sporting implement"},
      %{id: "bat|verb|1", definition: "To strike"}]
    si = %{tokens: [%{index: 1, n: 1, phrase: "bat"}],
      sense_candidates: %{1 => rows}, candidates_by_token: %{1 => rows}, active_cells: rows}
    {si, %{1 => rows}}
  end

  @constraint %{token_index: 1, surface: "bat", pos: "noun", role: :subject_head,
    signature: :finite_pp_clause, span: {0, 5}, reason: :replayed_structural_pos_incompatibility}

  test "physically removes only incompatible records from the merged active bucket" do
    {si, buckets} = fixture()
    {out, scored} = CandidatePruning.prune(si, buckets, [@constraint])
    assert Enum.map(scored[1], & &1.id) == ["bat|noun|1", "bat|noun|2"]
    assert out.sense_candidates[1] == scored[1]
    refute Map.has_key?(out.candidates_by_token, 1)
    assert out.active_cells == si.active_cells
    assert out.candidate_pruning.removed_count == 1
    assert [%{removed_ids: ["bat|verb|1"]}] = out.candidate_pruning.eliminations
  end

  test "no survivor, foreign identity, and disabled mode preserve the original bucket" do
    {si, buckets} = fixture()
    {_, kept} = CandidatePruning.prune(si, buckets, [%{@constraint | pos: "adjective"}])
    assert kept == buckets
    mixed = update_in(buckets[1], &(&1 ++ [%{id: "bat|phrase|fallback"}]))
    {_, kept} = CandidatePruning.prune(si, mixed, [@constraint])
    assert kept == mixed
    assert {^si, ^buckets} = CandidatePruning.prune(si, buckets, [])
  end
end
