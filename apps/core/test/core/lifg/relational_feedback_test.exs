defmodule Core.LIFG.RelationalFeedbackTest do
  use ExUnit.Case, async: true

  alias Core.LIFG.RelationalFeedback
  alias Core.SemanticInput

  defp input do
    finance = "bank|noun|finance"
    river_bank = "bank|noun|river"

    tokens = [
      %{index: 0, phrase: "river", n: 1, mw: false},
      %{index: 1, phrase: "bank", n: 1, mw: false}
    ]

    choices = [
      %{token_index: 0, id: "river|noun|1", score: 1.0},
      %{token_index: 1, id: finance, pos: "noun", score: 0.5,
        candidate_probs: %{finance => 0.5, river_bank => 0.5}}
    ]

    signatures = [
      %{id: :noun_phrase, span: {0, 1},
        roles: %{modifier: 0, head: 1},
        required_features: %{modifier: [:pos_noun], head: [:pos_noun]}}
    ]

    %SemanticInput{
      sentence: "river bank",
      tokens: tokens,
      trace: [],
      source: :test,
      lifg_choices: choices,
      semantic_choices: choices,
      sentence_signatures: signatures,
      sense_candidates: %{
        1 => [
          %{id: finance, lemma: "bank", pos: "noun",
            definition: "A financial institution."},
          %{id: river_bank, lemma: "bank", pos: "noun",
            definition: "The side of a river."}
        ]
      },
      atl_slate: %{
        constituents: [
          %{id: :noun_phrase, span: {0, 1}, status: :resolved,
            roles: %{
              modifier: %{token_index: 0, sense_id: "river|noun|1"},
              head: %{token_index: 1, sense_id: finance}
            }}
        ]
      }
    }
  end

  test "revises both lexical views and reprojects ATL from the revised sense" do
    out = RelationalFeedback.attach(input())

    assert out.lifg_feedback.applied?
    assert [%{token_index: 1, from: "bank|noun|finance",
              to: "bank|noun|river"}] = out.lifg_feedback.applied_revisions

    revised_word = Enum.find(out.lifg_choices, &(&1.token_index == 1))
    assert revised_word.id == "bank|noun|river"
    assert revised_word.relational_feedback_uncertain?
    assert revised_word.margin < 0.15
    assert Enum.find(out.semantic_choices, &(&1.token_index == 1)).id ==
             "bank|noun|river"

    summary = Core.Comprehension.Summary.build(out)
    assert "bank" in summary.uncertain
    refute "bank" in summary.understood
    assert summary.degraded?

    assert Enum.any?(out.atl_slate.constituents, fn
      %{id: :noun_phrase, status: :resolved,
        roles: %{head: %{sense_id: "bank|noun|river"}}} -> true
      _ -> false
    end)

    assert :ok = SemanticInput.validate_contract(out)
    assert [%{stage: :lifg_relational_feedback, decision: :revised} | _] = out.trace
  end

  test "observe-only mode reports evidence without changing winners or ATL" do
    si = input()
    out = RelationalFeedback.attach(si, apply?: false)

    assert out.lifg_feedback.mode == :observe_only
    assert out.lifg_feedback.recommended_changes == 1
    refute out.lifg_feedback.applied?
    assert out.lifg_choices == si.lifg_choices
    assert out.semantic_choices == si.semantic_choices
    assert out.atl_slate == si.atl_slate
  end

  defp span_question(target) do
    words = ["what", "does"] ++ String.split(target) ++ ["mean"]
    last = length(words) - 1
    old = "mean|proper_noun|1"
    new = "mean|verb|1"
    choices = [%{token_index: last, id: old, pos: "proper_noun",
      lemma: "mean", score: 0.8, candidate_probs: %{old => 0.8, new => 0.2}}]

    %SemanticInput{
      sentence: Enum.join(words, " ") <> "?", source: :test, intent: :define,
      tokens: Enum.with_index(words) |> Enum.map(fn {word, index} ->
        %{index: index, phrase: word, n: 1}
      end),
      active_cells: [
        %{norm: "mean", pos: "proper_noun", id: old},
        %{norm: "mean", pos: "verb", id: new}
      ],
      mwe_lexicon: [%{source: :db_lexicon, phrase: target, span: {2, last - 1},
        size: last - 2, senses: [%{id: target <> "|verb|1", pos: "verb"}]}],
      sense_candidates: %{last => [
        %{id: old, lemma: "mean", pos: "proper_noun", definition: "A software stack."},
        %{id: new, lemma: "mean", pos: "verb", definition: "To signify."}
      ]},
      lifg_choices: choices, semantic_choices: choices
    }
    |> Core.Syntax.Signatures.attach()
    |> Core.Syntax.RoleCompetition.attach()
  end

  test "span-aware definition grammar licenses a provisional cross-POS revision" do
    for expression <- ["take a dump", "give up", "look forward to"] do
      si = span_question(expression)
      last = length(si.tokens) - 1
      assert Enum.any?(si.sentence_signatures,
        &(&1.id == :meaning_span_question and &1.roles.predicate == last))
      assert %{status: :supported, pos: "verb"} = si.role_competition.roles[last]

      out = RelationalFeedback.attach(si)
      assert out.lifg_feedback.applied?
      assert [%{token_index: ^last, from: "mean|proper_noun|1", to: "mean|verb|1",
        reason: :independently_replayed_grammatical_role}] = out.lifg_feedback.applied_revisions
      assert [%{id: "mean|verb|1", pos: "verb", score: 0.2,
        relational_feedback_uncertain?: true,
        structural_revision: %{exact_sense_verified?: false}}] = out.lifg_choices
      assert out.semantic_choices == out.lifg_choices
      assert hd(out.lifg_choices).candidate_probs == hd(si.lifg_choices).candidate_probs
      assert out.sense_candidates == si.sense_candidates
      assert out.active_cells == si.active_cells
      assert Enum.any?(out.atl_slate.winners, &(&1.id == "mean|verb|1"))
      assert :ok = SemanticInput.validate_contract(out)
    end
  end

  test "cross-POS revision abstains on missing witnesses or missing probabilities" do
    si = span_question("take a dump")
    for invalid <- [
      %{si | mwe_lexicon: []},
      %{si | active_cells: []},
      %{si | lifg_choices: [Map.put(hd(si.lifg_choices), :candidate_probs, nil)]}
    ] do
      out = RelationalFeedback.attach(invalid)
      refute out.lifg_feedback.applied?
      assert out.lifg_choices == invalid.lifg_choices
      assert out.semantic_choices == invalid.semantic_choices
    end

    out = RelationalFeedback.attach(si, apply?: false)
    assert out.lifg_feedback.structural_recommended_changes == 1
    refute out.lifg_feedback.applied?
    assert out.lifg_choices == si.lifg_choices

    out = RelationalFeedback.attach(si, structural_pos?: false)
    refute out.lifg_feedback.applied?
    assert out.lifg_choices == si.lifg_choices
  end

  test "replayed adjective–noun pair revises canonical and raw winners together" do
    a = "grassy|adjective|1"
    terrain = "field|noun|1"
    study = "field|noun|2"
    det = "the|determiner|1"
    cells = [
      %{id: det, norm: "the", pos: "determiner"},
      %{id: a, norm: "grassy", pos: "adjective", definition: "Covered with grass."},
      %{id: terrain, norm: "field", pos: "noun", definition: "An area of land covered with grass."},
      %{id: study, norm: "field", pos: "noun", definition: "(figuratively) A domain of study."}]
    choices = [%{token_index: 0, id: det, lemma: "the", pos: "determiner", score: 1.0},
      %{token_index: 1, id: a, lemma: "grassy", pos: "adjective", score: 1.0,
        candidate_probs: %{a => 1.0}},
      %{token_index: 2, id: study, lemma: "field", pos: "noun", score: 0.51,
        candidate_probs: %{terrain => 0.49, study => 0.51}}]
    si = %SemanticInput{sentence: "the grassy field", source: :test,
      tokens: Enum.with_index(~w(the grassy field), fn word, index ->
        %{index: index, phrase: word, n: 1} end),
      active_cells: cells, lifg_choices: choices, semantic_choices: choices,
      sense_candidates: %{1 => [Enum.at(cells, 1)], 2 => Enum.drop(cells, 2)}}
      |> Core.Syntax.Signatures.attach()
      |> Core.Brain.ATL.ingest([])

    observed = RelationalFeedback.attach(si, apply?: false)
    assert observed.lifg_feedback.conceptual_competition.decisions != []
    assert observed.lifg_choices == choices
    out = RelationalFeedback.attach(si)
    assert out.lifg_feedback.applied?
    assert %{id: ^terrain, candidate_probs: priors, conceptual_revision: revision} =
      Enum.find(out.lifg_choices, &(&1.token_index == 2))
    assert priors == %{terrain => 0.49, study => 0.51}
    refute revision.exact_sense_verified?
    assert Enum.any?(out.semantic_choices, &(&1.id == terrain))
    assert Enum.any?(out.atl_slate.winners, &(&1.id == terrain))
    assert RelationalFeedback.attach(si, conceptual?: false).lifg_feedback.conceptual_competition.status == :disabled
    forged = %{si | active_cells: []}
    assert RelationalFeedback.attach(forged, apply?: false).lifg_feedback.conceptual_competition.decisions == []
  end

  test "replayed conceptual cohort reaches provisional composition without an exact flip" do
    det = "the|determiner|1"
    a = "grassy|adjective|1"
    one = "field|noun|1"
    two = "field|noun|2"
    other = "field|noun|3"
    cells = [
      %{id: det, norm: "the", pos: "determiner"},
      %{id: a, norm: "grassy", pos: "adjective", definition: "Covered with grass."},
      %{id: one, norm: "field", pos: "noun", definition: "An area of land covered with grass."},
      %{id: two, norm: "field", pos: "noun", definition: "An open area of land covered with grass."},
      %{id: other, norm: "field", pos: "noun", definition: "A domain of study."}]
    choices = [%{token_index: 0, id: det, lemma: "the", pos: "determiner", score: 1.0},
      %{token_index: 1, id: a, lemma: "grassy", pos: "adjective", score: 1.0,
        candidate_probs: %{a => 1.0}},
      %{token_index: 2, id: other, lemma: "field", pos: "noun", score: 0.34,
        candidate_probs: %{one => 0.33, two => 0.33, other => 0.34}}]
    si = %SemanticInput{sentence: "the grassy field", source: :test,
      tokens: Enum.with_index(~w(the grassy field), fn word, index ->
        %{index: index, phrase: word, n: 1} end),
      active_cells: cells, lifg_choices: choices, semantic_choices: choices,
      sense_candidates: %{1 => [Enum.at(cells, 1)], 2 => Enum.drop(cells, 2)}}
      |> Core.Syntax.Signatures.attach()
      |> Core.Brain.ATL.ingest([])
      |> RelationalFeedback.attach()
      |> Core.Semantic.Composition.attach()
    assert Enum.any?(si.semantic_choices, &(&1.id == other))
    assert [%{kind: :provisional_nominal_property, supported_head_ids: [^one, ^two],
      exact_sense_status: :unresolved, formally_verified?: false,
      factual_authority?: false}] = Core.Semantic.PartialConceptual.verified(si)
    assert Core.Semantic.PartialConceptual.verified(%{si | active_cells: []}) == []
    forged = Map.update!(si, :lifg_feedback, &Map.put(&1, :partial_constructions, [%{kind: :invented}]))
    assert Core.Semantic.PartialConceptual.verified(forged) == []
    context = Core.Brain.WM.Comprehension.context_from(si, %{understood: [], uncertain: ["field"]})
    assert context.partial_constructions == Core.Semantic.PartialConceptual.verified(si)
    assert context.understood == []
  end

  test "refuses to change an MWE-owned canonical role" do
    si = input()

    shadowed =
      update_in(si.semantic_choices, fn choices ->
        Enum.map(choices, fn
          %{token_index: 1} = choice -> Map.put(choice, :kind, :mwe)
          choice -> choice
        end)
      end)

    out = RelationalFeedback.attach(shadowed)
    refute out.lifg_feedback.applied?
    assert out.semantic_choices == shadowed.semantic_choices
    assert out.lifg_choices == shadowed.lifg_choices
  end
end
