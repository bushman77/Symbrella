defmodule Core.Response.Attach do
  @moduledoc """
  Attaches response planning output onto an SI (SemanticInput or map).

  Writes:
    • :response_tone
    • :response_text
    • :response_meta

  Design goals:
    • Never crash the pipeline (best-effort).
    • Accept %SemanticInput{} or a plain map.
    • Pull intent/keyword/confidence from (in order):
        1) SI fields
        2) si.emotion.from (Amygdala output)
        3) latest {:intent, %{...}} in si.trace
        4) fallback (:unknown, 0.0, sentence-as-text)
    • Optionally apply response guardrails if present.
  """

  alias Core.Agency.Command
  alias Core.Agency.Decision
  alias Core.SemanticInput
  alias Core.Response.Context
  alias Core.Response.RuntimeContext
  alias Core.Response.FinitePastResponseGate

  @type opts :: keyword()

  @stopwords MapSet.new([
               "a",
               "an",
               "the",
               "and",
               "or",
               "to",
               "of",
               "in",
               "on",
               "for",
               "with",
               "at",
               "by",
               "is",
               "are",
               "was",
               "were",
               "be",
               "been",
               "being",
               "i",
               "you",
               "he",
               "she",
               "it",
               "we",
               "they",
               "me",
               "him",
               "her",
               "us",
               "them",
               "my",
               "your",
               "his",
               "her",
               "its",
               "our",
               "their",
               "this",
               "that",
               "these",
               "those"
             ])

  @spec maybe_build_response_plan(SemanticInput.t() | map(), opts()) :: SemanticInput.t() | map()
  def maybe_build_response_plan(%{} = si, opts) do
    {result, attempted?} =
      case Keyword.get(opts, :response, :auto) do
        :off -> {si, false}
        false -> {si, false}
        _ -> {build_and_attach(si, opts), true}
      end

    attach_decision_lineage(si, result, attempted?)
  end

  def maybe_build_response_plan(other, _opts), do: other

  defp build_and_attach(%{} = si, opts) do
    if Code.ensure_loaded?(Core.Response) and function_exported?(Core.Response, :plan, 2) do
      si_like = build_response_si_like(si)
      mood_like = build_response_mood_like(si, opts)

      # Feature is explicitly per-call and never read from user text.
      # Run before the regular planner's eager memory and episodic lookups.
      case FinitePastResponseGate.route(si_like, opts, fn ->
             Core.Response.plan(si_like, mood_like)
           end) do
        {tone, text, meta} ->
          {si2, meta} = reconcile_action_selection(si, meta, mood_like)

          meta2 =
            meta
            |> ensure_map()
            |> Map.put_new(:allowed_norms, allowed_norms_from_tokens(si_get(si2, :tokens)))
            |> attach_action_selection_meta(si2)

          {tone2, text2, meta3} = maybe_apply_guardrails(si2, {tone, text, meta2}, opts)

          si2
          |> si_put(:response_tone, tone2)
          |> si_put(:response_text, text2)
          |> si_put(:response_meta, meta3)

        _ ->
          si
      end
    else
      si
    end
  rescue
    _ -> si
  catch
    _, _ -> si
  end

  # ─────────────────────── input shaping ───────────────────────

  defp build_response_si_like(%{} = si) do
    {intent, confidence, keyword, text} = pick_intent_conf_keyword_and_text(si)

    %{
      intent: intent,
      keyword: keyword,
      confidence: confidence,
      text: text,
      sentence: si_get(si, :sentence),
      evidence: si_get(si, :evidence),
      comprehension: si_get(si, :comprehension),
      # Post-LIFG compositional meaning has already been attached in Core.
      # Keep it through SI -> response planning; symbolic realization
      # revalidates the representation against the independent input.
      sentence_meaning: si_get(si, :sentence_meaning),
      # The attention-repair path only calls a lexical term "understood"
      # when this turn includes its dictionary-verified construction witness.
      lexical_constructions: si_get(si, :lexical_constructions),
      provisional_interpretation: si_get(si, :provisional_interpretation),
      metalinguistic_source: si_get(si, :metalinguistic_source),
      metalinguistic_claim: si_get(si, :metalinguistic_claim),
      construction_candidates: si_get(si, :construction_candidates),
      semantic_request_frame: si_get(si, :semantic_request_frame),
      role_competition: si_get(si, :role_competition),
      # The current, session-specific attentional frame. This is rechecked
      # against the Brain WM admission record before any native realization.
      wm_context: si_get(si, :wm_context),
      prefrontal: si_get(si, :prefrontal),
      control_signals: si_get(si, :control_signals),
      tokens: si_get(si, :tokens),
      active_cells: si_get(si, :active_cells),
      sense_candidates: si_get(si, :sense_candidates),
      lifg_choices: si_get(si, :lifg_choices),
      # Canonical post-MWE LIFG lexical winners can directly ground realization.
      semantic_choices: si_get(si, :semantic_choices),
      speech_act_frame: si_get(si, :speech_act_frame),
      # Preserve the original grammatical proof for event revalidation.
      sentence_signatures: si_get(si, :sentence_signatures),
      structural_competition: si_get(si, :structural_competition),
      compositional_derivation: si_get(si, :compositional_derivation),
      acc_conflict: si_get(si, :acc_conflict),
      perception: si_get(si, :perception),
      atl_slate: si_get(si, :atl_slate),
      episode: si_get(si, :episode),
      mwe_matches: si_get(si, :mwe_matches),
      self_model: si_get(si, :self_model),
      self_monitor: si_get(si, :self_monitor),
      self_memory_recall: si_get(si, :self_memory_recall),
      symbolic_frame: si_get(si, :symbolic_frame),
      episodic_candidates: si_get(si, :episodic_candidates),
      source: si_get(si, :source),
      experience_origin: si_get(si, :experience_origin),
      discourse_reference: si_get(si, :discourse_reference),
      selected_action: si_get(si, :selected_action),
      action_candidates: si_get(si, :action_candidates),
      action_meta: si_get(si, :action_meta),
      agency_decision: si_get(si, :agency_decision),
      agency_commands: si_get(si, :agency_commands),
      agency_command_results: si_get(si, :agency_command_results),
      turn_context: Context.from_si(si),
      # Only revalidated user-report SVO structure; cohort words remain
      # weak lexical hints, never verified dictionary sense IDs.
      projected_expression: Core.Response.ProjectedExpression.from_si(si),
      session_id: si_get(si, :session_id)
    }
  end

  defp pick_intent_conf_keyword_and_text(%{} = si) do
    from_emotion = get_in_map(si, [:emotion, :from]) || %{}
    from_trace = find_intent_trace(si) || %{}

    base_text =
      si_get(si, :sentence) ||
        si_get(si, :text) ||
        si_get(si, :keyword) ||
        Map.get(from_emotion, :keyword) ||
        Map.get(from_trace, :keyword) ||
        ""

    intent_si = si_get(si, :intent)
    intent_em = Map.get(from_emotion, :intent)
    intent_tr = Map.get(from_trace, :intent)

    intent =
      cond do
        intent_si not in [nil, :unknown, :other] -> intent_si
        intent_em not in [nil, :unknown, :other] -> intent_em
        intent_tr not in [nil, :unknown, :other] -> intent_tr
        true -> :unknown
      end

    conf_si = si_get(si, :confidence)
    conf_em = Map.get(from_emotion, :confidence)
    conf_tr = Map.get(from_trace, :confidence)

    confidence =
      cond do
        is_number(conf_si) -> conf_si
        is_number(conf_em) -> conf_em
        is_number(conf_tr) -> conf_tr
        true -> 0.0
      end

    keyword =
      si_get(si, :keyword) ||
        Map.get(from_emotion, :keyword) ||
        Map.get(from_trace, :keyword) ||
        base_text

    {intent, confidence, keyword, to_string(base_text)}
  end

  defp find_intent_trace(%{trace: tr}) when is_list(tr) do
    tr
    |> Enum.reverse()
    |> Enum.find_value(fn
      {:intent, %{} = payload} -> payload
      %{stage: :intent, meta: %{} = meta} -> meta
      _ -> nil
    end)
  end

  defp find_intent_trace(_), do: nil

  defp build_response_mood_like(%{} = si, _opts) do
    case RuntimeContext.mood_like() do
      %{} = live when map_size(live) > 0 ->
        live

      _ ->
        mood_like_from_si(si)
    end
  end

  defp mood_like_from_si(%{} = si) do
    case si_get(si, :mood) do
      %{} = mood ->
        %{mood: mood, tone_hint: tone_hint_from_emotion(si)}

      _ ->
        emotion = si_get(si, :emotion) || %{}
        latents = Map.get(emotion, :latents, %{})

        control = clamp01(Map.get(latents, :control, 0.0))
        threat = clamp01(Map.get(latents, :threat, 0.0))
        safety = clamp01(Map.get(latents, :safety, 0.0))
        reward = clamp01(Map.get(latents, :reward, 0.0))

        vigilance =
          clamp01(
            0.6 * threat +
              0.2 * (1.0 - safety) +
              0.2 * control
          )

        exploration = reward
        inhibition = control

        plasticity =
          clamp01(
            0.5 +
              0.3 * (reward - threat)
          )

        %{
          mood: %{
            exploration: exploration,
            inhibition: inhibition,
            vigilance: vigilance,
            plasticity: plasticity
          },
          tone_hint: tone_hint_from_emotion(si)
        }
    end
  end

  defp tone_hint_from_emotion(%{} = si) do
    case si_get(si, :emotion) do
      %{} = em -> Map.get(em, :tone_reaction)
      _ -> nil
    end
  end

  # ─────────────────────── guardrails (optional) ───────────────────────

  defp maybe_apply_guardrails(_si, {tone, text, meta}, _opts) do
    mod = Core.Response.Guardrails

    cond do
      Code.ensure_loaded?(mod) and function_exported?(mod, :run, 3) ->
        ctx = %{allowed_norms: Map.get(meta, :allowed_norms)}
        normalize_guardrails_return(mod.run(text, ctx, meta), tone, text, meta)

      Code.ensure_loaded?(mod) and function_exported?(mod, :enforce, 3) ->
        ctx = %{allowed_norms: Map.get(meta, :allowed_norms)}
        normalize_guardrails_return(mod.enforce(text, ctx, meta), tone, text, meta)

      Code.ensure_loaded?(mod) and function_exported?(mod, :apply, 3) ->
        ctx = %{allowed_norms: Map.get(meta, :allowed_norms)}
        normalize_guardrails_return(mod.apply(text, ctx, meta), tone, text, meta)

      true ->
        {tone, text, meta}
    end
  rescue
    _ -> {tone, text, meta}
  end

  defp normalize_guardrails_return(ret, tone, text, meta) do
    case ret do
      {t2, txt2, meta2} -> {t2, txt2, ensure_map(meta2)}
      {txt2, meta2} -> {tone, txt2, ensure_map(meta2)}
      txt2 when is_binary(txt2) -> {tone, txt2, meta}
      _ -> {tone, text, meta}
    end
  end

  # ─────────────────────── allowlist helper ───────────────────────

  defp allowed_norms_from_tokens(tokens) when is_list(tokens) do
    tokens
    |> Enum.flat_map(fn
      %{phrase: p} = tok ->
        n = Map.get(tok, :n, 1)
        mw = Map.get(tok, :mw, false)

        if n == 1 and mw in [false, nil] do
          [norm_text(p)]
        else
          []
        end

      p when is_binary(p) ->
        [norm_text(p)]

      _ ->
        []
    end)
    |> Enum.reject(&(&1 in [nil, ""]))
    |> Enum.reject(&MapSet.member?(@stopwords, &1))
    |> Enum.reject(&Regex.match?(~r/\s/u, &1))
    |> MapSet.new()
  end

  defp allowed_norms_from_tokens(_), do: MapSet.new()

  # ─────────────────────── small utils ───────────────────────

  defp norm_text(v) do
    cond do
      Code.ensure_loaded?(Core.Text) and function_exported?(Core.Text, :normalize, 1) ->
        Core.Text.normalize(v)

      true ->
        v
        |> to_string()
        |> String.downcase()
        |> String.trim()
        |> String.replace(~r/^\p{P}+/u, "")
        |> String.replace(~r/\p{P}+$/u, "")
        |> String.replace(~r/\s+/u, " ")
    end
  end

  defp clamp01(x) when is_number(x), do: min(1.0, max(0.0, x))
  defp clamp01(_), do: 0.0

  defp ensure_map(%{} = m), do: m
  defp ensure_map(_), do: %{}

  defp si_get(%SemanticInput{} = si, k), do: Map.get(si, k)
  defp si_get(%{} = si, k), do: Map.get(si, k)
  defp si_get(_, _), do: nil

  defp si_put(%SemanticInput{} = si, k, v), do: Map.put(si, k, v)
  defp si_put(%{} = si, k, v), do: Map.put(si, k, v)

  defp get_in_map(map, path) when is_map(map) do
    Enum.reduce(path, map, fn key, acc ->
      case acc do
        %{} = m -> Map.get(m, key)
        _ -> nil
      end
    end)
  end

  # Observational bookkeeping only. The response plan and its existing
  # decision/permission behavior have already completed by this point.
  defp attach_decision_lineage(original, result, attempted?) do
    previous = si_get(original, :decision_lineage)
    prior = if is_map(previous), do: previous, else: %{}
    initial_meta = si_get(original, :action_meta)
    initial_meta = if is_map(initial_meta), do: initial_meta, else: %{}
    shadow = Map.get(initial_meta, :prefrontal_shadow)
    shadow = if is_map(shadow), do: shadow, else: %{}

    initial = Map.get(prior, :initial_action, si_get(original, :selected_action))
    final = si_get(result, :selected_action)
    completed? = attempted? and is_map(si_get(result, :response_meta))

    {reconciliation, reason} =
      cond do
        not attempted? -> {:not_planned, :response_disabled}
        not completed? -> {:not_planned, :response_unavailable}
        is_nil(initial) -> {:not_recorded, :initial_action_unavailable}
        is_nil(final) -> {:not_recorded, :final_action_unavailable}
        initial != final -> {:reconciled, :social_intent_reconciliation}
        true -> {:unchanged, :action_preserved}
      end

    lineage =
      prior
      |> Map.put(:v, 1)
      |> Map.put(:initial_action, initial)
      |> Map.put(:final_action, final)
      |> Map.put_new(:initial_safety_gate, Map.get(initial_meta, :safety_gate))
      |> Map.put(:final_safety_gate, result |> si_get(:action_meta) |> safety_gate())
      |> Map.put_new(:initial_decision_trace_id, decision_trace_id(original))
      |> Map.put(:final_decision_trace_id, decision_trace_id(result))
      |> Map.put_new(:shadow_action, Map.get(shadow, :shadow_selected))
      |> Map.put_new(:shadow_status, Map.get(shadow, :status))
      |> Map.put_new(:shadow_applied_keys, Map.get(shadow, :applied_keys, []))
      |> Map.put_new(:initial_command_statuses, command_statuses(si_get(original, :agency_command_results)))
      |> Map.put(:final_command_statuses, command_statuses(si_get(result, :agency_command_results)))
      |> Map.put(:reconciliation, reconciliation)
      |> Map.put(:reason, reason)
      |> Map.put(:delivery_status, :not_observed)

    si_put(result, :decision_lineage, lineage)
  end

  defp safety_gate(%{} = meta), do: Map.get(meta, :safety_gate)
  defp safety_gate(_), do: nil

  defp decision_trace_id(si) do
    case si_get(si, :agency_decision) do
      %{trace_id: id} when is_binary(id) -> id
      _ -> nil
    end
  end

  defp command_statuses(results) when is_list(results) do
    results
    |> Enum.take(12)
    |> Enum.map(fn
      %{status: status} when is_atom(status) -> status
      _ -> :unknown
    end)
  end

  defp command_statuses(_), do: []

  defp reconcile_action_selection(si, meta, mood_like) when is_map(si) and is_map(meta) do
    if stale_social_action_selection?(si, meta) do
      result = conversational_action_result(mood_like)
      ctx = action_context(si, meta, mood_like)
      decision = Decision.from_action_result(result, ctx)
      commands = Command.from_decision(decision)

      si2 =
        si
        |> si_put(:selected_action, result.selected)
        |> si_put(:action_candidates, result.candidates)
        |> si_put(:action_meta, result)
        |> si_put(:agency_decision, decision)
        |> si_put(:agency_commands, commands)
        |> si_put(:agency_command_results, [])

      meta2 =
        meta
        |> Map.put(:agency_decision, decision)
        |> Map.put(:agency_commands, commands)
        |> Map.put(:agency_command_results, [])

      {si2, meta2}
    else
      {si, meta}
    end
  end

  defp reconcile_action_selection(si, meta, _mood_like), do: {si, ensure_map(meta)}

  defp stale_social_action_selection?(si, meta) do
    social_intent?(Map.get(meta, :intent_inferred)) and stale_action_selection?(si)
  end

  defp social_intent?(intent),
    do: intent in [:greet, :greeting, :gratitude, :smalltalk, :feedback]

  defp stale_action_selection?(si) do
    selected = si_get(si, :selected_action)
    reason = si |> si_get(:action_meta) |> selected_action_reason()

    selected in [nil, :ask_clarifying_question, :observe_silently] or
      reason in [:low_confidence, :unknown_intent, :avoid_overconfident_action]
  end

  defp selected_action_reason(%{} = action_meta) do
    case Map.get(action_meta, :selected_candidate, Map.get(action_meta, "selected_candidate")) do
      %{} = selected -> Map.get(selected, :reason, Map.get(selected, "reason"))
      _ -> Map.get(action_meta, :selected_reason, Map.get(action_meta, "selected_reason"))
    end
  end

  defp selected_action_reason(_), do: nil

  defp conversational_action_result(mood_like) do
    {inh, exp} = mood_values(mood_like)

    candidates =
      [
        action_candidate(:answer_user, 0.62, :conversation_continuation, speech_required?: true),
        action_candidate(:observe_silently, 0.34 + 0.10 * inh, :low_pressure_turn),
        action_candidate(:store_memory, 0.26 + 0.04 * exp, :possible_relationship_context,
          memory_relevant?: true
        )
      ]
      |> Enum.map(&Map.update!(&1, :score, fn score -> score |> clamp01() |> Float.round(4) end))

    selected = List.first(candidates)

    %{
      version: "action_selector.v1",
      selected: selected.action,
      selected_candidate: selected,
      candidates: candidates,
      confidence: selected.score,
      safety_gate: :approved,
      safety: %{decision: :approved, reason: :text_internal_action, action: selected.action}
    }
  end

  defp action_candidate(action, score, reason, opts \\ []) do
    %{
      action: action,
      score: score,
      reason: reason,
      speech_required?: Keyword.get(opts, :speech_required?, false),
      memory_relevant?: Keyword.get(opts, :memory_relevant?, false)
    }
  end

  defp mood_values(%{} = mood_like) do
    mood = Map.get(mood_like, :mood, %{})
    {number(Map.get(mood, :inhibition)), number(Map.get(mood, :exploration))}
  end

  defp mood_values(_), do: {0.0, 0.0}

  defp action_context(si, meta, mood_like) do
    %{
      intent: Map.get(meta, :intent_inferred),
      confidence: Map.get(meta, :confidence),
      mood: Map.get(mood_like, :mood),
      self_model: si_get(si, :self_model),
      self_monitor: si_get(si, :self_monitor),
      session_id: si_get(si, :session_id)
    }
  end

  defp attach_action_selection_meta(meta, si) when is_map(meta) and is_map(si) do
    meta
    |> maybe_put_meta(:agent_selected_action, si_get(si, :selected_action))
    |> maybe_put_meta(:agent_action_candidates, si_get(si, :action_candidates))
    |> maybe_put_meta(:agent_action_meta, si_get(si, :action_meta))
    |> maybe_put_meta(:agency_decision, si_get(si, :agency_decision))
    |> maybe_put_meta(:agency_commands, si_get(si, :agency_commands))
    |> maybe_put_meta(:agency_command_results, si_get(si, :agency_command_results))
  end

  defp attach_action_selection_meta(meta, _si), do: meta

  defp maybe_put_meta(meta, _key, nil), do: meta
  defp maybe_put_meta(meta, _key, []), do: meta
  defp maybe_put_meta(meta, key, value), do: Map.put_new(meta, key, value)

  defp number(value) when is_integer(value), do: value * 1.0
  defp number(value) when is_float(value), do: value
  defp number(_), do: 0.0
end
