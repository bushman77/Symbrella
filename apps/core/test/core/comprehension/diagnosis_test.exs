defmodule Core.Comprehension.DiagnosisTest do
  use ExUnit.Case, async: true

  alias Core.Comprehension.{Diagnosis, Summary}
  alias Core.Curiosity.ComprehensionGaps

  test "names the actual weak/fallback causes without promoting LIFG scores to understanding" do
    si = %{
      sentence: "what does the ambiguous word mean?",
      source: :user,
      session_id: "session-diagnosis",
      intent: :question,
      lifg_choices: [
        %{id: "word|noun|fallback", lemma: "word", score: 0.35,
          token_index: 0},
        %{id: "mean|verb|0", lemma: "mean", score: 0.41,
          token_index: 1}
      ],
      structural_competition: %{status: :preferred},
      sentence_meaning: %{status: :provisional},
      integration_audit: %{status: :consistent},
      lifg_feedback: %{mode: :bounded_reanalysis, applied?: false}
    }

    summary = Summary.build(si)
    assert summary.degraded?
    assert :weak_decision_rate_high in summary.reasons
    assert :fallback_rate_high in summary.reasons
    assert summary.understood == []

    diagnosis = Diagnosis.assess(Map.put(si, :comprehension, summary))
    assert diagnosis.reasons == summary.reasons
    assert diagnosis.choice_count == 2
    assert diagnosis.weak_rate == 1.0
    assert diagnosis.fallback_rate == 0.5
    assert diagnosis.verified_lexical_count == 0
    assert diagnosis.structural_status == :preferred
    assert diagnosis.sentence_meaning_status == :provisional
    assert diagnosis.integration_status == :consistent
    assert diagnosis.feedback_mode == :bounded_reanalysis
    assert diagnosis.feedback_applied == false
    assert diagnosis.repair_hint == :review_lexical_evidence
    assert diagnosis.curiosity_gap_gate == :needs_unresolved_content
    refute inspect(diagnosis) =~ "ambiguous word"
  end

  test "structurally interpreted does not imply independently verified lexical meaning" do
    si = %{
      comprehension: %{
        degraded?: false, reasons: [], understood: [],
        uncertain: [], unresolved: [], lexical_meanings: [],
        stats: %{total: 3, weak_rate: 0.0, fallback_rate: 0.0,
                 unresolved_content: 0}
      },
      structural_competition: %{status: :preferred},
      sentence_meaning: %{status: :structurally_interpreted},
      integration_audit: %{status: :consistent}
    }

    diagnosis = Diagnosis.assess(si)
    assert diagnosis.verified_lexical_count == 0
    assert diagnosis.sentence_meaning_status == :structurally_interpreted
    assert diagnosis.repair_hint == :not_indicated
    assert diagnosis.curiosity_gap_gate == :not_degraded
    assert diagnosis.feedback_mode == :not_observed
    assert diagnosis.feedback_applied == :not_observed
  end

  test "gap review requires uncertainty plus unresolved content and same-session user origin" do
    summary = %{
      degraded?: true, reasons: [:unresolved_content_tokens],
      understood: [], uncertain: ["PRIVATE uncertainty"],
      unresolved: ["PRIVATE unresolved"], lexical_meanings: [],
      stats: %{total: 2, weak_rate: 0.25, fallback_rate: 0.0,
               unresolved_content: 1}
    }
    user = %{
      source: :prod, experience_origin: :user_turn,
      session_id: "same-session", sentence: "PRIVATE utterance",
      comprehension: summary
    }

    diagnosis = Diagnosis.assess(user)
    assert diagnosis.curiosity_gap_gate == :eligible_for_review
    assert diagnosis.repair_hint == :review_unresolved_content
    assert diagnosis.unresolved_content_count == 1
    refute inspect(diagnosis) =~ "PRIVATE"

    assert Diagnosis.assess(%{user | session_id: nil}).curiosity_gap_gate == :needs_session
    assert Diagnosis.assess(%{user | experience_origin: :system}).curiosity_gap_gate ==
             :needs_user_origin
    assert Diagnosis.assess(%{user | sentence: nil}).curiosity_gap_gate == :needs_input
    without_unresolved =
      Diagnosis.assess(%{user | comprehension: %{summary | unresolved: []}})
    assert without_unresolved.curiosity_gap_gate == :needs_unresolved_content
  end

  test "missing lexical choices merit review without fabricating a feedback revision" do
    si = %{
      comprehension: %{
        degraded?: true, reasons: [:no_lifg_choices],
        understood: [], uncertain: [], unresolved: [],
        lexical_meanings: [],
        stats: %{total: 0, weak_rate: 0.0, fallback_rate: 0.0,
                 unresolved_content: 0}
      },
      lifg_feedback: %{mode: :observe_only}
    }

    diagnosis = Diagnosis.assess(si)
    assert diagnosis.choice_count == 0
    assert diagnosis.reasons == [:no_lifg_choices]
    assert diagnosis.repair_hint == :review_missing_choices
    assert diagnosis.feedback_mode == :observe_only
    assert diagnosis.feedback_applied == :not_observed
    assert diagnosis.curiosity_gap_gate == :needs_uncertainty
  end

  test "unknown metadata fails closed to bounded enum fields" do
    si = %{
      comprehension: %{
        degraded?: true, reasons: [:unrecognized_reason, :fallback_rate_high,
                                   :fallback_rate_high, "PRIVATE"],
        uncertain: ["PRIVATE"], unresolved: [], lexical_meanings: [],
        stats: %{total: 100_001, weak_rate: -1.0, fallback_rate: 40.0,
                 unresolved_content: -3}
      },
      structural_competition: %{status: :invented_status},
      sentence_meaning: %{status: :fake_verified},
      integration_audit: %{status: :untrusted},
      lifg_feedback: %{mode: :invented_mode, applied?: true,
                       applied_revisions: [%{from: "PRIVATE"}]}
    }
    diagnosis = Diagnosis.assess(si)

    assert diagnosis.reasons == [:fallback_rate_high]
    assert diagnosis.choice_count == nil
    assert diagnosis.weak_rate == nil
    assert diagnosis.fallback_rate == nil
    assert diagnosis.unresolved_content_count == nil
    assert diagnosis.structural_status == :not_observed
    assert diagnosis.sentence_meaning_status == :not_observed
    assert diagnosis.integration_status == :not_observed
    assert diagnosis.feedback_mode == :not_observed
    assert diagnosis.feedback_applied == true
    assert diagnosis.curiosity_gap_gate == :needs_unresolved_content
    refute inspect(diagnosis) =~ "PRIVATE"
  end

  test "no summary yields no new diagnosis instead of inventing a reason" do
    assert Diagnosis.assess(%{}) == %{}
    assert Diagnosis.assess(nil) == %{}
  end

  # P-010 (T-002): the diagnosis gate must agree with the gate it mirrors,
  # Core.Curiosity.ComprehensionGaps.from_completed_turn/2.
  defp gate_si(overrides) do
    base = %{
      source: :user,
      session_id: "gate-parity",
      sentence: "I have a glimmerflux.",
      comprehension: %{
        degraded?: true,
        reasons: [:unresolved_content_tokens],
        uncertain: ["glimmerflux"],
        unresolved: ["glimmerflux"],
        understood: [],
        lexical_meanings: [],
        stats: %{total: 1, weak_rate: 1.0, fallback_rate: 0.0, unresolved_content: 1}
      }
    }

    Enum.reduce(overrides, base, fn
      {:comprehension, c}, acc -> %{acc | comprehension: Map.merge(acc.comprehension, c)}
      {k, v}, acc -> Map.put(acc, k, v)
    end)
  end

  # {name, overrides, eligible_by_the_real_gate?}
  @gate_cases [
    {"valid", %{}, true},
    {"one nonblank among junk", %{comprehension: %{unresolved: [nil, "x"]}}, true},
    {"empty-string unresolved", %{comprehension: %{unresolved: [""]}}, false},
    {"nil unresolved item", %{comprehension: %{unresolved: [nil]}}, false},
    {"whitespace unresolved", %{comprehension: %{unresolved: ["  "]}}, false},
    {"mixed blank items", %{comprehension: %{unresolved: [nil, ""]}}, false},
    {"no unresolved", %{comprehension: %{unresolved: []}}, false},
    {"no uncertain", %{comprehension: %{uncertain: []}}, false},
    {"not degraded", %{comprehension: %{degraded?: false}}, false},
    {"no session", %{session_id: nil}, false},
    {"assistant source", %{source: :assistant}, false},
    {"empty sentence", %{sentence: ""}, false}
  ]

  for {name, overrides, eligible?} <- @gate_cases do
    test "gap gate agrees with ComprehensionGaps: #{name}" do
      si = gate_si(unquote(Macro.escape(overrides)))
      real = match?({:ok, _}, ComprehensionGaps.from_completed_turn(si, si.session_id))

      # Anchor the table so a wrong expectation cannot hide behind parity.
      assert real == unquote(eligible?)
      assert (Diagnosis.assess(si).curiosity_gap_gate == :eligible_for_review) == real
    end
  end
  test "zero lexical gaps do not establish stimulus understanding" do
    si = %{
      comprehension: %{degraded?: false, reasons: [], recognized_topics: [],
        stats: %{total: 4, unresolved_content: 0}},
      sentence_meaning: %{status: :not_yet_interpreted, sentence: "PRIVATE"},
      reference_resolution: %{status: :ambiguous, candidates: [%{target: "PRIVATE"}]}
    }

    diagnosis = Diagnosis.assess(si)
    assert diagnosis.unresolved_content_count == 0
    assert diagnosis.stimulus.interpretation == :no_interpretation
    assert diagnosis.stimulus.open_slot_count == nil
    assert diagnosis.stimulus.topic_anchor_count == 0
    assert diagnosis.stimulus.reference_status == :ambiguous
    assert diagnosis.stimulus.reference_candidate_count == 1
    refute inspect(diagnosis.stimulus) =~ "PRIVATE"
  end

  test "open semantic slots and speaker-report provenance remain separate" do
    si = %{
      comprehension: %{recognized_topics: ["PRIVATE"]},
      sentence_meaning: %{status: :structurally_interpreted,
        unresolved: [:actor_referent],
        proposition: %{epistemic_status: :user_reported_unverified, content: "PRIVATE"}}
    }

    receipt = Diagnosis.assess(si).stimulus
    assert receipt.interpretation == :structure_with_open_slots
    assert receipt.open_slot_count == 1
    assert receipt.topic_anchor_count == 1
    assert receipt.proposition_status == :user_reported_unverified
    assert receipt.reference_status == :not_observed
    refute inspect(receipt) =~ "PRIVATE"
  end

end
