defmodule Core.Response.Meta do
  @moduledoc """
  Metadata, profile classification, and planner explanation builders.
  """

  @spec build(map()) :: map()
  def build(%{
        decision: decision,
        intent0: intent0,
        intent: intent,
        conf: conf,
        confidence_bucket: confidence_bucket,
        risk_bucket: risk_bucket,
        profile: profile,
        benign?: benign?,
        hostile?: hostile?,
        tone_hint: tone_hint,
        mood_sample: mood_sample,
        skill: skill,
        guard: guard,
        session_id: session_id,
        extracted_name: extracted_name,
        planner_explanation: planner_explanation,
        curiosity_probe: curiosity_probe,
        response_source: response_source,
        response_fallback_reason: response_fallback_reason,
        response_reflection: response_reflection,
        agency_decision: agency_decision,
        agency_commands: agency_commands,
        agency_command_results: agency_command_results,
        agency_memory: agency_memory
      }) do
    %{
      policy_version: decision.policy_version,
      intent_inferred: intent,
      intent_original: intent0,
      confidence: conf,
      confidence_bucket: confidence_bucket,
      risk_bucket: risk_bucket,
      tone: decision.tone,
      mode: decision.mode,
      action: decision.action,
      profile: profile,
      benign: benign?,
      hostile: hostile?,
      tone_hint: tone_hint,
      mood_sample: mood_sample,
      scores: decision.scores,
      overrides: decision.overrides,
      chosen_skill: (skill && skill.id) || nil,
      skill_reason: (skill && skill.reason) || nil,
      guardrail?: guard.guardrail?,
      approve_token?: guard.approve_token?,
      guardrail_flags: guard.flags,
      session_id: session_id,
      user_name: extracted_name,
      explanation: planner_explanation,
      response_source: response_source,
      response_fallback_reason: response_fallback_reason,
      response_reflection: reflection_summary(response_reflection),
      curiosity_probe: curiosity_probe,
      self_state: Map.get(decision, :self_state),
      self_state_effects: Map.get(decision, :self_state_effects, []),
      agency_decision: agency_decision,
      agency_commands: agency_commands,
      agency_command_results: agency_command_results,
      agency_memory: agency_memory
    }
  end

  # Only bounded review diagnostics enter chat metadata. The full trace stays
  # in telemetry; optional model-draft previews are dev-only and never include
  # system prompts. Otherwise Explain cannot distinguish a skipped revision
  # from a rejected one, despite telemetry recording the correct outcome.
  defp reflection_summary(%{} = reflection) do
    reflection
    |> Map.take([:status, :issues, :applied?, :repair_count, :critique,
                 :draft_sha256, :final_sha256])
    |> maybe_put_answer_revision(Map.get(reflection, :answer_revision))
    |> maybe_put_code_request_repair(Map.get(reflection, :code_request_repair))
    |> maybe_put_grounded_revision(Map.get(reflection, :grounded_revision))
    |> maybe_put_authoritative_plan(Map.get(reflection, :authoritative_plan))
    |> maybe_put_projected_expression_repair(
      Map.get(reflection, :projected_expression_repair))
    |> maybe_put_semantic_role_fidelity(
      Map.get(reflection, :semantic_role_fidelity))
    |> maybe_put_symbolic_realization(reflection)
    |> maybe_put_lexical_definition(reflection)
    |> maybe_put_open_question_boundary(reflection)
    |> maybe_put_news_discovery(reflection)
    |> maybe_put_metalinguistic_acknowledgment(reflection)
  end

  defp reflection_summary(_), do: nil

  # Carry only bounded non-factual acknowledgment evidence into Explain.
  # Never copy source_term or class_term, which are user-provided lexemes.
  defp maybe_put_metalinguistic_acknowledgment(summary,
         %{status: :metalinguistic_classification_acknowledged,
           semantic_verified?: false, factual_claims?: false,
           dictionary_learned?: false, llm_called?: false} = reflection) do
    Map.merge(summary, Map.take(reflection,
      [:provenance, :evidence_level, :semantic_verified?,
       :factual_claims?, :dictionary_learned?, :llm_called?]))
  end

  defp maybe_put_metalinguistic_acknowledgment(summary, _), do: summary

  # This evidence is a selected lexical witness, not a verified dictionary
  # interpretation. Expose it separately so Explain cannot overstate it.
  defp maybe_put_symbolic_realization(summary, %{status: :symbolic_realized} = reflection) do
    Map.merge(summary, Map.take(reflection,
      [:speech_act, :temporal_anchor, :addressee, :provenance,
       :lexical_witness, :semantic_verified?, :llm_called?,
       :interpreted_speech_act, :speaker, :vocative, :event_kind,
       :source_frame, :evidence_level, :event_occurrence_verified?,
       :exact_verb_sense_verified?, :response_is_memory_acknowledgment?,
       :factual_claims?, :compositional_proof_verified?, :construction,
       :proof_steps, :strategy_operation,
       :nominal_proof_verified?, :event_proof_verified?,
       :typed_cross_turn_join_verified?, :referent_verified?,
       :temporal_report_order_verified?, :actual_event_order_verified?,
       :exact_dictionary_sense_verified?]))
    |> maybe_put_report_source(reflection)
    |> maybe_put_social_components(reflection)
  end

  defp maybe_put_symbolic_realization(summary, _), do: summary

  defp maybe_put_report_source(summary, %{provenance: :speaker_report, source_turn_sha256: digest})
       when is_binary(digest) and byte_size(digest) == 64 do
    if Regex.match?(~r/\A[a-f0-9]{64}\z/, digest),
      do: Map.put(summary, :source_turn_sha256, digest), else: summary
  end
  defp maybe_put_report_source(summary, _), do: summary

  # Preserve only the two closed, validated P-008 social-act sequences.
  # Arbitrary component lists from a reflection never cross into Explain.
  defp maybe_put_social_components(summary,
         %{interpreted_speech_act: :social_update_query,
           social_components: [:greeting, :social_update_query]}) do
    Map.put(summary, :social_components, [:greeting, :social_update_query])
  end

  defp maybe_put_social_components(summary,
         %{interpreted_speech_act: :social_update_query,
           social_components: [:social_update_query]}) do
    Map.put(summary, :social_components, [:social_update_query])
  end

  defp maybe_put_social_components(summary, _), do: summary

  # Open-question diagnostics describe a recognized request, not a
  # verified opinion or external event. Keep only bounded status fields:
  # topic text and arbitrary SI/WM material are not copied into Explain.
  defp maybe_put_open_question_boundary(summary,
         %{status: :open_question_evidence_boundary} = reflection) do
    Map.merge(summary, Map.take(reflection, [
      :requested_operation, :missing_evidence, :provenance,
      :topic_grounded?, :semantic_verified?, :external_facts_verified?,
      :factual_claims?, :llm_called?
    ]))
  end

  defp maybe_put_open_question_boundary(summary, _), do: summary

  # News discovery reports bounded retrieval status only. Raw headlines and
  # query strings belong in source evidence, not in Explain metadata.
  defp maybe_put_news_discovery(summary,
         %{status: :symbolic_news_discovery} = reflection) do
    Map.merge(summary, Map.take(reflection, [
      :outcome, :requested_operation, :provenance, :retrieval_status,
      :retrieval_resolution, :source_count, :content_scope,
      :article_contents_verified?, :external_facts_verified?,
      :factual_claims?, :llm_called?
    ]))
  end

  defp maybe_put_news_discovery(summary, _), do: summary

  # Only the requested word and bounded lexical counts leave the response
  # planner, not the raw dictionary slate or untrusted gloss text.
  defp maybe_put_lexical_definition(summary, %{status: status} = reflection)
       when status in [:lexical_definition, :lexical_definition_ambiguous,
                       :lexical_definition_missing] do
    Map.merge(summary, Map.take(reflection,
      [:requested_term, :construction, :provenance, :candidate_definitions,
       :returned_definitions, :selected_sense_verified?,
       :lexicon_rows_used?, :semantic_verified?, :factual_claims?,
       :llm_called?]))
  end

  defp maybe_put_lexical_definition(summary, _), do: summary

  # Keep bounded retry outcomes inspectable without exposing prompts or drafts.
  defp maybe_put_answer_revision(summary, revision) when is_map(revision) do
    Map.put(summary, :answer_revision,
      Map.take(revision, [:attempted?, :outcome, :issue]))
  end

  defp maybe_put_answer_revision(summary, _), do: summary

  # Report only the bounded outcome, never generated source or prompts.
  defp maybe_put_code_request_repair(summary, %{} = repair) do
    Map.put(summary, :code_request_repair,
      Map.take(repair, [
        :attempted?, :outcome, :selected_source, :source_verified?,
        :executed?, :persisted?
      ]))
  end

  defp maybe_put_code_request_repair(summary, _), do: summary

  defp maybe_put_grounded_revision(summary, %{} = revision) do
    safe_fields =
      Map.take(revision, [
        :attempted?, :outcome, :source, :prior_issues, :candidate_issues
      ])

    safe_fields =
      if Application.get_env(:core, :expose_llm_drafts_in_explain?, false) do
        previews =
          revision
          |> Map.take([:first_draft, :candidate])
          |> Enum.flat_map(fn
            {key, value} when is_binary(value) ->
              [{key, String.slice(value, 0, 500)}]

            _ ->
              []
          end)
          |> Map.new()

        Map.merge(safe_fields, previews)
      else
        safe_fields
      end

    Map.put(summary, :grounded_revision, safe_fields)
  end

  defp maybe_put_grounded_revision(summary, _), do: summary

  defp maybe_put_authoritative_plan(summary, %{} = plan) do
    Map.put(summary, :authoritative_plan,
      Map.take(plan, [
        :kind, :status, :outcome, :source_count,
        :selected_style, :style_source, :fallback?
      ]))
  end

  defp maybe_put_authoritative_plan(summary, _), do: summary

  # This response-only review outcome is safe to expose in Explain.
  # Keep compact structural provenance; never copy model drafts, user
  # content, system prompts, or the underlying cohort glossary.
  defp maybe_put_projected_expression_repair(summary, %{} = repair) do
    Map.put(summary, :projected_expression_repair,
      Map.take(repair, [
        :attempted?, :applied?, :trigger, :source,
        :original_reflection_status, :promoted_sense?, :stored_memory?
      ]))
  end

  defp maybe_put_projected_expression_repair(summary, _), do: summary

  defp maybe_put_semantic_role_fidelity(summary, %{} = audit) do
    Map.put(summary, :semantic_role_fidelity,
      Map.take(audit, [
        :status, :reason, :mismatched_roles, :source, :draft_scope,
        :event_truth_verified?, :exact_sense_verified?,
        :modified_cognition?
      ]))
  end

  defp maybe_put_semantic_role_fidelity(summary, _), do: summary

  @spec classify_profile(map(), map(), map()) :: atom()
  def classify_profile(features, decision, guard) do
    scores = decision.scores || %{}

    case Map.get(scores, :profile) do
      p
      when p in [
             :warm_collaborator,
             :gentle_bug_coach,
             :calm_explainer,
             :trust_repair,
             :supportive_care
           ] ->
        p

      _ ->
        cond do
          features.intent == :health_support or decision.mode == :supportive_care ->
            :supportive_care

          guard.guardrail? or features.risk_bucket == :high or
            features.intent in [:abuse, :illicit_request] or features.hostile? ->
            :firm_guardian

          decision.mode == :explainer ->
            :calm_explainer

          decision.tone == :warm and decision.mode == :collaborator ->
            :warm_collaborator

          decision.mode == :coach and features.intent == :bug ->
            :gentle_bug_coach

          true ->
            :generic
        end
    end
  end

  @spec planner_explanation(
          atom(),
          number(),
          atom(),
          atom(),
          atom() | nil,
          number(),
          number(),
          number(),
          boolean(),
          boolean(),
          atom(),
          term()
        ) ::
          map()
  def planner_explanation(
        intent,
        conf,
        tone,
        mode,
        tone_hint,
        vig,
        inh,
        exp,
        benign?,
        hostile?,
        risk_bucket,
        overrides
      ) do
    reasons =
      because_reasons(tone, vig, inh, exp, benign?, hostile?, risk_bucket, tone_hint, overrides)

    text =
      "intent=#{inspect(intent)}(#{fmtf(conf, 2)}) → tone=#{inspect(tone)}" <>
        reason_suffix(reasons) <>
        mode_suffix(mode) <>
        hint_suffix(tone_hint)

    %{
      text: text,
      intent: %{label: intent, confidence: conf},
      tone: %{chosen: tone, because: reasons},
      mode: mode,
      overrides: %{
        benign_override?: benign?,
        tone_hint: tone_hint
      },
      context: %{
        vigilance: vig,
        inhibition: inh,
        exploration: exp,
        hostile_text?: hostile?,
        risk_bucket: risk_bucket
      }
    }
  end

  @spec bucket_confidence(number()) :: :low | :med | :high
  def bucket_confidence(c) when c <= 0.35, do: :low
  def bucket_confidence(c) when c <= 0.70, do: :med
  def bucket_confidence(_), do: :high

  @spec bucket_vigilance(number()) :: :extreme | :high | :normal
  def bucket_vigilance(v) when v >= 0.98, do: :extreme
  def bucket_vigilance(v) when v >= 0.85, do: :high
  def bucket_vigilance(_), do: :normal

  defp because_reasons(:deescalate, vig, _inh, _exp, _b, h, risk, _hint, _ovr) do
    []
    |> maybe_add(vig >= 0.98, :vigilance_extreme)
    |> maybe_add(vig >= 0.85 and vig < 0.98, :vigilance_high)
    |> maybe_add(h, :hostile_text)
    |> maybe_add(risk == :high, :guardrail_risk)
    |> default_reason()
  end

  defp because_reasons(:warm, vig, inh, exp, b, _h, _risk, _hint, _ovr) do
    []
    |> maybe_add(b, :benign_text)
    |> maybe_add(exp >= 0.35 and inh >= 0.30 and vig < 0.98, :explore_ok)
    |> default_reason()
  end

  defp because_reasons(:neutral, vig, inh, exp, _b, _h, risk, _hint, _ovr) do
    []
    |> maybe_add(risk == :high, :guardrail_risk)
    |> maybe_add(vig >= 0.98, :vigilance_extreme)
    |> maybe_add(vig < 0.98 and not (exp >= 0.45 and inh >= 0.35), :conservative)
    |> default_reason()
  end

  defp because_reasons(:firm, _vig, _inh, _exp, _b, _h, _risk, _hint, _ovr),
    do: [:focus_enforcement]

  defp because_reasons(_other, _vig, _inh, _exp, _b, _h, _risk, _hint, _ovr),
    do: [:policy_default]

  defp default_reason([]), do: [:policy_default]
  defp default_reason(list), do: list

  defp maybe_add(list, true, item), do: list ++ [item]
  defp maybe_add(list, false, _item), do: list

  defp reason_suffix(list), do: " because=" <> Enum.map_join(list, ",", &to_string/1)

  defp mode_suffix(nil), do: ""
  defp mode_suffix(mode), do: " · mode=" <> to_string(mode)

  defp hint_suffix(nil), do: ""
  defp hint_suffix(hint), do: " [hint=" <> to_string(hint) <> "]"

  defp fmtf(v, decimals) when is_number(v),
    do: :erlang.float_to_binary(v * 1.0, decimals: decimals)

  defp fmtf(_v, _d), do: "0.00"
end
