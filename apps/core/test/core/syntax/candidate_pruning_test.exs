defmodule Core.Syntax.CandidatePruningTest do
  use ExUnit.Case, async: true
  alias Core.Syntax.{Signatures, RoleCompetition, CandidatePruning}
  alias Core.SemanticInput

  defp fixture do
    words = ~w(the bat flew through the cave)
    cells = for {word, pos} <- [{"the", "determiner"}, {"bat", "noun"}, {"bat", "verb"},
      {"flew", "verb"}, {"through", "preposition"}, {"cave", "noun"}] do
      base = %{id: word <> "|" <> pos <> "|1", norm: word, pos: pos}
      if word == "flew", do: Map.merge(base, %{semantic_atoms: ~w(tag:form-of tag:past),
        definition: "simple past of fly"}), else: base
    end
    %SemanticInput{sentence: Enum.join(words, " ") <> ".", intent: :statement,
      tokens: Enum.with_index(words, fn word, index -> %{phrase: word, index: index, n: 1} end),
      active_cells: cells}
    |> Signatures.attach()
    |> RoleCompetition.attach()
  end

  test "replay constrains the independently supported subject and predicate" do
    si = fixture()
    plan = CandidatePruning.plan(si)
    assert Enum.any?(plan, &(&1.token_index == 1 and &1.pos == "noun"))
    assert Enum.any?(plan, &(&1.token_index == 2 and &1.pos == "verb"))
    assert CandidatePruning.plan(%{si | active_cells: []}) == []
    assert CandidatePruning.plan(%{si | sentence_signatures: []}) == []
  end

  test "a live phrase span protects the words it covers" do
    si = fixture()
    unit = %{span: {1, 2}, phrase: "bat flew", source: :db_lexicon, size: 2,
      senses: [%{id: "bat flew|verb|1", pos: "verb"}]}
    plan = CandidatePruning.plan(%{si | mwe_lexicon: [unit]})
    refute Enum.any?(plan, &(&1.token_index in [1, 2]))
  end
end
