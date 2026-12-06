defmodule Brain.LIFG.PredicateRootWitnessTest do
  use ExUnit.Case, async: true
  alias Brain.LIFG.ContextFit

  test "finite roots retain dictionary identity and handle reordered labels and punctuation" do
    for {surface, gloss} <- [
      {"flew", "(form-of, past) simple past of fly"},
      {"flew", "(dialectal, form-of, past) simple past tense of fly."},
      {"flies", "(form-of, indicative, present) third-person singular simple present indicative of fly"}
    ] do
      id = "#{surface}|verb|1"
      assert [%{root: "fly", id: ^id}] =
        ContextFit.finite_form_roots(%{id: id, definition: gloss}, String.capitalize(surface) <> ".")
    end
  end

  test "nonfinite, nonattested, noun, fallback and negated references are not roots" do
    for cell <- [
      %{id: "flew|verb|1", definition: "simple past of fly"},
      %{id: "flew|verb|1", definition: "(form-of) past participle of fly"},
      %{id: "flew|noun|1", definition: "(form-of) simple past of fly"},
      %{id: "flew|verb|fallback", definition: "(form-of) simple past of fly"},
      %{id: "flew|verb|1", definition: "(form-of) not simple past of fly"}
    ] do
      assert ContextFit.finite_form_roots(cell, "flew") == []
    end
  end
end
