defmodule Core.MWE.GrammarPrecedenceTest do
  use ExUnit.Case, async: true

  alias Core.MWE.GrammarPrecedence

  test "keeps what is it compositional when a verb continues the question" do
    for sentence <- ["What is it sitting on?", "What is it used for?"] do
      assert GrammarPrecedence.incompatible_question_mwe?(
               %{sentence: sentence},
               "what is it",
               ["interjection"]
             )
    end
  end

  test "punctuation-free copular locative blocks interjection promotion with POS evidence" do
    words = ~w(is it in the blue drawer anymore)
    poses = ~w(auxiliary pronoun preposition determiner adjective noun adverb)
    si = %{
      sentence: Enum.join(words, " "),
      tokens: Enum.with_index(words, fn phrase, index -> %{phrase: phrase, index: index, n: 1} end),
      active_cells: Enum.zip(words, poses) |> Enum.map(fn {norm, pos} -> %{norm: norm, pos: pos} end)
    }

    assert GrammarPrecedence.incompatible_question_mwe?(si, "is it", ["interjection"])
    assert %{id: :polar_containment_question, temporal_scope: :continuation,
      container: "the blue drawer"} = Core.Syntax.Signatures.polar_location_question(si)
    refute GrammarPrecedence.incompatible_question_mwe?(%{sentence: "Is it?"}, "is it", ["interjection"])
  end

  test "preserves a standalone what is it phrase" do
    refute GrammarPrecedence.incompatible_question_mwe?(
             %{sentence: "What is it?"},
             "what is it",
             ["interjection"]
           )
  end
end
