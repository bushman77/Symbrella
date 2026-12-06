defmodule Brain.LIFG.ConceptualCompatibilityTest do
  use ExUnit.Case, async: true
  alias Brain.LIFG.ConceptualCompatibility, as: C

  defp fixture do
    a = "grassy|adjective|1"
    b = "field|noun|1"
    c = "field|noun|2"
    choices = [%{token_index: 1, id: a, candidate_probs: %{a => 1.0}},
      %{token_index: 2, id: c, candidate_probs: %{b => 0.49, c => 0.51}}]
    %{tokens: [%{index: 0, phrase: "the", n: 1}, %{index: 1, phrase: "grassy", n: 1},
        %{index: 2, phrase: "field", n: 1}], lifg_choices: choices, semantic_choices: choices,
      sense_candidates: %{1 => [%{id: a, definition: "Covered with grass."}],
        2 => [%{id: b, definition: "An area of land covered with grass."},
          %{id: c, definition: "(figuratively) A domain of study."}]}}
  end
  @edge %{modifier: 1, head: 2, span: {0, 2}}

  test "joint evidence can revise a noun with unchanged lexical priors" do
    si = fixture()
    result = C.evaluate(si, [@edge])
    assert result.pairs_evaluated == 2
    assert [%{status: :revision_proposed, preferred_pair: %{head_id: "field|noun|1"}}] = result.edges
    assert [%{proposed_id: "field|noun|1", posterior: %{"field|noun|1" => 0.49,
      "field|noun|2" => 0.51}, exact_sense_verified?: false}] = result.decisions
    refute result.factual_authority?
  end

  test "unknown or tied evidence does not invent an exact sense" do
    si = fixture()
    unknown = put_in(si.sense_candidates[1], [%{id: "grassy|adjective|1", definition: ""}])
    assert C.evaluate(unknown, [@edge]).decisions == []
    tied = put_in(si.sense_candidates[2], [
      %{id: "field|noun|1", definition: "An area of land covered with grass."},
      %{id: "field|noun|2", definition: "An area of land covered with grass."}])
    assert [%{status: :joint_tie_or_weak_margin}] = C.evaluate(tied, [@edge]).edges
  end

  test "near-tied physical meanings support a provisional group without an exact flip" do
    si = fixture()
    priors = %{"field|noun|1" => 0.33, "field|noun|3" => 0.33,
      "field|noun|2" => 0.34}
    raw = List.update_at(si.lifg_choices, 1, &Map.put(&1, :candidate_probs, priors))
    si = %{si | lifg_choices: raw, semantic_choices: raw}
    si = update_in(si.sense_candidates[2], &(&1 ++ [
      %{id: "field|noun|3", definition: "An area of land covered with grass."}]))
    report = C.evaluate(si, [@edge])
    assert report.decisions == []
    assert [%{status: :joint_tie_or_weak_margin, conceptual_cohort: cohort}] = report.edges
    assert cohort.supported_head_ids == ["field|noun|1", "field|noun|3"]
    assert cohort.exact_sense_status == :unresolved
    refute cohort.factual_authority?
    assert cohort.category_margin > 0.05
  end

  test "candidate partitions are reversible and do not renormalize" do
    priors = %{"field|noun|1" => 0.3, "field|verb|1" => 0.7}
    view = Brain.LIFG.SignatureFilter.partition(priors, "field", ["noun"])
    assert view.eligible == %{"field|noun|1" => 0.3}
    assert view.suppressed == %{"field|verb|1" => 0.7}
    assert Map.merge(view.eligible, view.suppressed) == priors
    assert Brain.LIFG.SignatureFilter.partition(priors, "field", ["verb"]).eligible ==
      %{"field|verb|1" => 0.7}
  end

  test "contrast language is not positive shared-term evidence" do
    si = fixture()
    si = put_in(si.sense_candidates[1], [%{id: "grassy|adjective|1",
      definition: "Existing in thought, as opposed to an object."}])
    si = put_in(si.sense_candidates[2], [
      %{id: "field|noun|1", definition: "An object."},
      %{id: "field|noun|2", definition: "A domain of study."}])
    assert [%{status: :no_positive_evidence, conceptual_cohort: nil}] =
      C.evaluate(si, [@edge]).edges
  end

  test "truncated priors, MWE ownership, overlapping edges and ablation abstain" do
    si = fixture()
    raw = List.update_at(si.lifg_choices, 1, &Map.put(&1, :candidate_probs, %{"field|noun|2" => 0.51}))
    assert C.evaluate(%{si | lifg_choices: raw}, [@edge]).decisions == []
    canonical = List.update_at(si.semantic_choices, 1, &Map.put(&1, :kind, :mwe))
    assert C.evaluate(%{si | semantic_choices: canonical}, [@edge]).decisions == []
    assert C.evaluate(si, [@edge, %{modifier: 1, head: 3, span: {0, 3}}]).decisions == []
    assert C.evaluate(si, [@edge], conceptual?: false).status == :disabled
  end
end
