# apps/symbrella_web/lib/symbrella_web/live/home_live.ex
defmodule SymbrellaWeb.HomeLive do
  use SymbrellaWeb, :live_view
  require Logger

  alias SymbrellaWeb.ChatLive.HTML, as: ChatHTML
  alias SymbrellaWeb.ChatHistory
  alias SymbrellaWeb.BrainRuntime
  alias SymbrellaWeb.HomeLive.MoodBadge
  alias SymbrellaWeb.HomeLive.ExplainEvidence
  alias Core.Response
  alias Core.Response.FinitePastResponseGate
  alias Core.Curiosity.EpisodeProbe
  alias Core.LexicalExplain

  @choice_preview_limit 3
  @def_char_limit 120
  @senses_modal_limit 24

  # ─────────────────────────────────────────────────────────────────────────────
  # LiveView
  # ─────────────────────────────────────────────────────────────────────────────

  @impl true
  def mount(_params, session, socket) do
    session_id = Map.fetch!(session, "symbrella_chat_session_id")
    initial = initial_messages(session_id)

    initial_text_by_id =
      Map.new(initial, fn msg ->
        {msg.id, Map.get(msg, :explain_text, msg.text)}
      end)

    initial_explain_by_id =
      Map.new(initial, fn msg ->
        payload =
          case Map.get(msg, :explain_payload) do
            %{} = saved ->
              ChatHTML.enrich_saved_payload(saved, Map.get(msg, :si))

            _ ->
              ChatHTML.explain_payload_for(%{
                id: msg.id,
                text: Map.get(msg, :explain_text, msg.text)
              })
          end

        {msg.id, payload}
      end)

    {:ok,
     socket
     |> assign(
       page_title: "Chat",
       camera_preview?: Brain.Camera.preview_enabled?(),
       draft: "",
       bot_typing: false,
       pending_task: nil,
       pending_user_turn: nil,
       pending_visual_context: nil,
       cancelled_ref: nil,
       session_id: session_id,
       explain_open?: false,
       explain_payload: %{},
       curiosity_idle_ref: nil,
       message_text_by_id: initial_text_by_id,
       explain_by_id: initial_explain_by_id
     )
     |> stream(:messages, initial)
     |> schedule_curiosity_idle()}
  end

  @impl true
  def handle_event("update_draft", %{"message" => text}, socket) do
    {:noreply, assign(socket, :draft, to_string(text))}
  end

  @impl true
  def handle_event("send", %{"message" => raw}, socket) do
    received_at_ms = System.system_time(:millisecond)
    text = sanitize_user_text(raw)

    cond do
      text == "" ->
        {:noreply, socket}

      socket.assigns.bot_typing ->
        {:noreply, socket}

      true ->
        msg_id = "u-" <> Integer.to_string(System.unique_integer([:positive]))
        visual_context = BrainRuntime.visual_snapshot(received_at_ms)

        msg = %{
          id: msg_id,
          role: :user,
          text: text,
          session_id: socket.assigns.session_id
        }

        socket =
          socket
          |> cancel_curiosity_idle()
          |> stream_insert(:messages, msg)
          |> assign(
            draft: "",
            bot_typing: true,
            pending_visual_context: visual_context,
            pending_user_turn: %{
              id: "turn-" <> Base.encode16(:crypto.strong_rand_bytes(16), case: :lower),
              text: text
            },
            cancelled_ref: nil,
            message_text_by_id: Map.put(socket.assigns.message_text_by_id, msg_id, text)
          )
          |> push_event("chat:clear-input", %{})
          |> push_event("chat:scroll", %{to: "composer"})

        ChatHistory.append(socket.assigns.session_id, msg)

        trace_id = socket.assigns.pending_user_turn.id
        session_id = socket.assigns.session_id

        task =
          Task.Supervisor.async_nolink(Symbrella.TaskSup, fn ->
            Core.CognitiveTrace.with_trace(trace_id, fn ->
              if training_archive_enabled?(), do: Brain.Hippocampus.TurnTrace.start()

              planned =
                Core.CognitiveTrace.stage(:chat_route, fn ->
                  build_planned_reply(text, session_id)
                end)

              if training_archive_enabled?() do
                trace = Brain.Hippocampus.TurnTrace.finish_with_status()

                planned
                |> Map.put(:hippocampal_events, trace.events)
                |> Map.put(:worker_trace_status, trace.status)
                |> Map.put(:runtime_observation, Core.TrainingArchive.RuntimeObservation.capture())
              else
                planned
              end
            end)
          end)

        {:noreply, assign(socket, :pending_task, task)}
    end
  end

  @impl true
  def handle_event("explain_open", %{"id" => id} = params, socket) do
    text =
      case params do
        %{"text" => t} when is_binary(t) -> t
        _ -> Map.get(socket.assigns.message_text_by_id, id, "")
      end

    payload =
      socket.assigns.explain_by_id[id] ||
        ChatHTML.explain_payload_for(%{id: id, text: text})

    {:noreply, assign(socket, explain_open?: true, explain_payload: payload)}
  end

  @impl true
  def handle_event("explain_close", _params, socket) do
    {:noreply, assign(socket, explain_open?: false, explain_payload: %{})}
  end

  @impl true
  def handle_event("stop", _params, socket) do
    case socket.assigns.pending_task do
      %Task{} = task ->
        _ = Task.shutdown(task, :brutal_kill)
        Process.demonitor(task.ref, [:flush])

        bot_id = "x-" <> Integer.to_string(System.unique_integer([:positive]))
        bot_text = "(stopped)"

        payload = ChatHTML.explain_payload_for(%{id: bot_id, text: bot_text,
          visual_context: socket.assigns.pending_visual_context})
        stopped = %{id: bot_id, role: :assistant, text: bot_text,
          mods: MoodBadge.build(%{}), explain_payload: payload}

        ChatHistory.append(socket.assigns.session_id, stopped)

        {:noreply,
         socket
         |> assign(
           bot_typing: false,
           cancelled_ref: task.ref,
           pending_task: nil,
           pending_user_turn: nil,

           pending_visual_context: nil,           message_text_by_id: Map.put(socket.assigns.message_text_by_id, bot_id, bot_text),
           explain_by_id: Map.put(socket.assigns.explain_by_id, bot_id, payload)
         )
         |> stream_insert(:messages, stopped)
         |> push_event("chat:scroll", %{to: "composer"})}

      _ ->
        {:noreply, socket}
    end
  end

  @impl true
  def handle_info({ref, payload}, %{assigns: %{pending_task: %Task{ref: ref}}} = socket) do
    Process.demonitor(ref, [:flush])

    # The worker trace covers cognitive processing. A second, local trace
    # covers any final identity-memory correction in this LiveView process.
    if training_archive_enabled?(), do: Brain.Hippocampus.TurnTrace.start()

    reply =
      payload
      |> to_bot_reply()
      |> enforce_identity_reply()

    final_trace =
      if training_archive_enabled?(),
        do: Brain.Hippocampus.TurnTrace.finish_with_status(),
        else: %{events: [], status: %{status: "disabled"}}

    worker_memory_events = Map.get(reply, :hippocampal_events) || []

    reply =
      reply
      |> Map.put(:hippocampal_events, worker_memory_events ++ final_trace.events)
      |> Map.put(:final_trace_status, final_trace.status)

    original_text = reply.text
    tone = Map.get(reply, :tone)
    meta = Map.get(reply, :meta)
    si = Map.get(reply, :si, %{})

    # Replace only an explicitly recognized stock module follow-up. Other
    # replies retain their text, and genuine questions are never duplicated.
    clarification =
      Core.Curiosity.ClarificationLoop.observe(
        socket.assigns.session_id, si, original_text, meta || %{}
      )
    reply_text = Core.Curiosity.ClarificationLoop.display_text(original_text, clarification)
    meta =
      if match?({:replace_generic, _, _}, clarification) do
        history_status =
          Core.Response.LlmChatHistory.replace_last_assistant(
            socket.assigns.session_id,
            Map.get(si, :sentence, ""),
            original_text,
            reply_text
          )

        meta
        |> Kernel.||(%{})
        |> Map.put(:clarification_delivery, :replaced_generic_question)
        |> Map.put(:clarification_history_sync, history_status)
      else
        meta
      end
    reply =
      reply
      |> Map.put(:text, reply_text)
      |> Map.put(:meta, meta)
      |> Core.StateDump.capture(:chat_reply)
    symbolic_frame = Map.get(reply, :symbolic_frame) || Map.get(si, :symbolic_frame)

    action_meta =
      Map.get(reply, :action_meta) ||
        Map.get(si, :action_meta) ||
        map_get(meta, :agent_action_meta)

    selected_action =
      Map.get(reply, :selected_action) ||
        Map.get(si, :selected_action) ||
        map_get(meta, :agent_selected_action) ||
        map_get(action_meta || %{}, :selected)

    action_candidates =
      Map.get(reply, :action_candidates) ||
        Map.get(si, :action_candidates) ||
        map_get(meta, :agent_action_candidates) ||
        map_get(action_meta || %{}, :candidates, [])

    explain_text =
      case Map.get(reply, :explain_text, reply_text) do
        original when is_binary(original) ->
          if String.starts_with?(original, original_text),
            do: String.replace_prefix(original, original_text, reply_text),
            else: reply_text

        _ ->
          reply_text
      end
    senses_selected = Map.get(reply, :senses_selected, [])
    # This is the same SemanticInput the console/API diagnostics report.
    # Pass a compact read-only projection; never reconstruct meaning from
    # the assistant's conversational text or from isolated word choices.
    cognition = ExplainEvidence.from_si(si)

    intent = map_get(meta, :intent_inferred) || Map.get(si, :intent)
    confidence = map_get(meta, :confidence) || Map.get(si, :confidence)

    bot_id = "b-" <> Integer.to_string(System.unique_integer([:positive]))

    explain_payload =
      ChatHTML.explain_payload_for(%{
        id: bot_id,
        text: explain_text,
        tone: tone,
        intent: intent,
        confidence: confidence,
        from: meta || %{},
        senses_selected: senses_selected,
        cognition: cognition,
        visual_context: socket.assigns.pending_visual_context,
        symbolic_frame: symbolic_frame,
        selected_action: selected_action,
        action_candidates: action_candidates,
        action_meta: action_meta
      })

    bot = %{
      id: bot_id,
      role: :assistant,
      text: reply_text,
      tone: tone,
      meta: meta,
      session_id: Map.get(si, :session_id) || socket.assigns.session_id,
      si: si,
      mods: MoodBadge.build(meta),
      explain_text: explain_text,
      explain_payload: explain_payload
    }

    ChatHistory.append(socket.assigns.session_id, bot)

    maybe_archive_completed_turn(
      socket.assigns,
      bot_id,
      reply_text,
      si,
      meta,
      Map.get(reply, :hippocampal_events, []),
      Map.get(reply, :runtime_observation),
      Map.get(reply, :pipeline_status),
      Map.get(reply, :worker_trace_status),
      Map.get(reply, :final_trace_status)
    )

    socket =
      socket
      |> assign(
        bot_typing: false,
        pending_task: nil,
        pending_user_turn: nil,

        pending_visual_context: nil,        message_text_by_id: Map.put(socket.assigns.message_text_by_id, bot_id, explain_text),
        explain_by_id: Map.put(socket.assigns.explain_by_id, bot_id, explain_payload)
      )
      |> stream_insert(:messages, bot)
      |> maybe_display_clarification(clarification)
      |> push_event("chat:scroll", %{to: "composer"})
      |> schedule_curiosity_idle()

    {:noreply, socket}
  end

  @impl true
  def handle_info({ref, _payload}, socket) when is_reference(ref) do
    {:noreply, socket}
  end

  @impl true
  def handle_info({:telemetry, _event, _measurements, _metadata}, socket) do
    {:noreply, socket}
  end

  @impl true
  def handle_info({:DOWN, ref, :process, _pid, reason}, socket) do
    cond do
      socket.assigns.cancelled_ref == ref ->
        {:noreply, assign(socket, cancelled_ref: nil)}

      match?(%Task{ref: ^ref}, socket.assigns.pending_task) ->
        bot_id = "e-" <> Integer.to_string(System.unique_integer([:positive]))
        bot_text = "Oops—my brain hit a snag: #{Exception.format_exit(reason)}"

        payload = ChatHTML.explain_payload_for(%{id: bot_id, text: bot_text,
          visual_context: socket.assigns.pending_visual_context})

        msg = %{
          id: bot_id,
          role: :assistant,
          text: bot_text,
          explain_payload: payload
        }

        ChatHistory.append(socket.assigns.session_id, msg)

        {:noreply,
         socket
         |> assign(
           bot_typing: false,
           pending_task: nil,
           pending_user_turn: nil,

           pending_visual_context: nil,           message_text_by_id: Map.put(socket.assigns.message_text_by_id, bot_id, bot_text),
           explain_by_id: Map.put(socket.assigns.explain_by_id, bot_id, payload)
         )
         |> stream_insert(:messages, msg)
         |> push_event("chat:scroll", %{to: "composer"})
         |> schedule_curiosity_idle()}

      true ->
        {:noreply, socket}
    end
  end

  @impl true
  def handle_info({:curiosity_idle, ref}, socket) do
    cond do
      not match?({^ref, _timer_ref}, socket.assigns.curiosity_idle_ref) ->
        {:noreply, socket}

      socket.assigns.bot_typing or match?(%Task{}, socket.assigns.pending_task) ->
        {:noreply, schedule_curiosity_idle(socket)}

      true ->
        socket = assign(socket, :curiosity_idle_ref, nil)

        case EpisodeProbe.idle_question(socket.assigns.session_id) do
          {:ok, question, meta} ->
            bot_id = "c-" <> Integer.to_string(System.unique_integer([:positive]))

            explain_payload =
              ChatHTML.explain_payload_for(%{
                id: bot_id,
                text: question,
                tone: :curious,
                intent: :curiosity,
                confidence: meta[:uncertainty],
                from: meta
              })

            bot = %{
              id: bot_id,
              role: :assistant,
              text: question,
              tone: :curious,
              meta: meta,
              mods: MoodBadge.build(meta),
              explain_text: question,
              explain_payload: explain_payload
            }

            ChatHistory.append(socket.assigns.session_id, bot)

            {:noreply,
             socket
             |> assign(
               message_text_by_id: Map.put(socket.assigns.message_text_by_id, bot_id, question),
               explain_by_id: Map.put(socket.assigns.explain_by_id, bot_id, explain_payload)
             )
             |> stream_insert(:messages, bot)
             |> push_event("chat:scroll", %{to: "composer"})
             |> schedule_curiosity_idle()}

          :none ->
            {:noreply, schedule_curiosity_idle(socket)}
        end
    end
  end

  defp maybe_display_clarification(socket, {:ask, question, diagnostics}) do
    prompt_id = "clarification-" <> Integer.to_string(System.unique_integer([:positive]))
    payload = ChatHTML.explain_payload_for(%{
      id: prompt_id, text: question, tone: :curious,
      intent: :clarification, from: diagnostics
    })
    bot = %{id: prompt_id, role: :assistant, text: question, tone: :curious,
      meta: diagnostics, session_id: socket.assigns.session_id,
      explain_text: question, explain_payload: payload}
    ChatHistory.append(socket.assigns.session_id, bot)
    socket
    |> assign(
      message_text_by_id: Map.put(socket.assigns.message_text_by_id, prompt_id, question),
      explain_by_id: Map.put(socket.assigns.explain_by_id, prompt_id, payload)
    )
    |> stream_insert(:messages, bot)
  end

  defp maybe_display_clarification(socket, _), do: socket

  @impl true
  def render(assigns), do: ChatHTML.chat(assigns)

  # Archive only replies corresponding to a completed human message.
  # Curiosity / cancellation / crash messages do not masquerade as training turns.
  defp training_archive_enabled? do
    Application.get_env(:core, Core.TrainingArchive, [])
    |> Keyword.get(:enabled?, false)
    |> Kernel.==(true)
  end

  defp maybe_archive_completed_turn(
         assigns, bot_id, reply_text, si, meta, events,
         runtime_observation, pipeline_status, worker_trace_status, final_trace_status
       ) do
    case Map.get(assigns, :pending_user_turn) do
      %{id: turn_id, text: user_text} ->
        case Core.TrainingArchive.record_turn(%{
               turn_id: turn_id,
               session_id: assigns.session_id,
               user_text: user_text,
               assistant_text: reply_text,
               assistant_message_id: bot_id,
               si: si,
               response_meta: meta,
               hippocampal_events: events,
               runtime_observation: runtime_observation,
               pipeline_status: pipeline_status,
               hippocampal_trace: %{
                 worker: worker_trace_status,
                 final: final_trace_status
               }
             }) do
          {:error, reason} ->
            Logger.warning("[TrainingArchive] could not record turn: #{inspect(reason)}")

          _ ->
            :ok
        end

      _ ->
        :ok
    end
  end

  defp initial_messages(session_id) do
    case ChatHistory.list(session_id) |> sanitize_cached_messages() do
      [] -> [%{id: "m1", role: :assistant, text: "Welcome to Symbrella chat  👋"}]
      messages -> messages
    end
  end

  defp schedule_curiosity_idle(socket) do
    socket = cancel_curiosity_idle(socket)

    if connected?(socket) and curiosity_idle_enabled?() and curiosity_idle_ms() > 0 do
      ref = make_ref()
      timer_ref = Process.send_after(self(), {:curiosity_idle, ref}, curiosity_idle_ms())
      assign(socket, :curiosity_idle_ref, {ref, timer_ref})
    else
      assign(socket, :curiosity_idle_ref, nil)
    end
  end

  defp cancel_curiosity_idle(socket) do
    case Map.get(socket.assigns, :curiosity_idle_ref) do
      nil -> socket
      {_ref, timer_ref} -> Process.cancel_timer(timer_ref)
      timer_ref when is_reference(timer_ref) -> Process.cancel_timer(timer_ref)
    end

    assign(socket, :curiosity_idle_ref, nil)
  end

  defp curiosity_idle_ms do
    home_live_config()
    |> Keyword.get(:curiosity_idle_ms, 180_000)
    |> case do
      value when is_integer(value) and value >= 0 -> value
      _ -> 180_000
    end
  end

  defp curiosity_idle_enabled? do
    home_live_config()
    |> Keyword.get(:curiosity_idle_enabled?, false)
    |> Kernel.==(true)
  end

  defp home_live_config do
    Application.get_env(:symbrella_web, __MODULE__, [])
  end

  # Both independent opt-ins are required before the UI may use Phase 3.
  # No user text, query string, or browser parameter can enable the gate.
  defp finite_past_chat_enabled? do
    config = home_live_config()

    Keyword.get(config, :finite_past_discourse_ledger?, false) == true and
      Keyword.get(config, :finite_past_response_arbitration?, false) == true
  end

  # ─────────────────────────────────────────────────────────────────────────────
  # Planner integration
  # ─────────────────────────────────────────────────────────────────────────────
  defp build_planned_reply(user_text, session_id) do
    memory_si_like = %{
      session_id: session_id,
      intent: :unknown,
      confidence: 1.0,
      text: user_text,
      source: :user
    }

    # The memory fast path executes before Core's semantic pipeline. When an
    # opted-in same-session finite-past question has a terminal arbitration
    # decision, bypass this fast path and let Core's guarded planner handle it.
    skip_memory? =
      finite_past_chat_enabled?() and
        FinitePastResponseGate.skip_legacy_fast_path?(
          session_id, user_text, true)

    memory_reply =
      if not skip_memory? and Code.ensure_loaded?(Response) and
           function_exported?(Response, :memory_reply, 1) do
        Response.memory_reply(memory_si_like)
      end

    case memory_reply do
      {tone, reply_text, meta} ->
        # Memory replies bypass the normal response recorder. Invalidate any
        # preceding population-proof receipt so "how do you know that?" cannot
        # accidentally explain an older, no-longer-adjacent assistant reply.
        :ok = Core.Response.VerifiedAnswerReceipt.clear(session_id)

        # The memory answer remains authoritative. Nevertheless, run this
        # user utterance through the non-response comprehension path, so STM,
        # same-session WM and evidence-gated neuron activity do not stall on
        # turns satisfied directly by Hippocampus.
        {si, semantic_status} =
          if Keyword.get(home_live_config(), :memory_continuity?, true) do
            case Core.Brain.MemoryFastPathContinuity.run(user_text, session_id) do
              {:ok, comprehended} ->
                {comprehended, "comprehension_only"}

              {:error, reason} ->
                Logger.warning("[MemoryContinuity] skipped: #{inspect(reason)}")
                {memory_si_like, "failed"}
            end
          else
            {memory_si_like, "disabled"}
          end

        %{
          text: reply_text,
          tone: tone,
          meta: meta,
          si: si,
          senses_selected: [],
          explain_text: reply_text,
          pipeline_status: %{route: "memory_fast_path", semantic_pipeline: semantic_status}
        }

      nil ->
        user_text
        |> build_semantic_reply(session_id)
        |> enforce_identity_reply(user_text)
        |> Map.put(:pipeline_status, %{route: "semantic_pipeline", semantic_pipeline: "completed"})
    end
  end

  defp build_semantic_reply(user_text, session_id) do
    si =
      Core.resolve_input(user_text,
        mode: :prod,
        experience_origin: :user_turn,
        enrich_lexicon?: true,
        lexicon_stage?: true,
        lifg_opts: [grammar_weight: 1.0],
        session_id: session_id,
        finite_past_discourse_ledger?: finite_past_chat_enabled?(),
        finite_past_response_arbitration?: finite_past_chat_enabled?()
      )
      |> Map.put(:session_id, session_id)

    lexical_tail = build_lexical_tail(si)
    mood = mood_from_si(si)

    si_like = %{
      session_id: session_id,
      intent: Map.get(si, :intent, :unknown),
      confidence: Map.get(si, :confidence, 0.0),
      keyword: Map.get(si, :keyword, ""),
      text: user_text,
      tokens: Map.get(si, :tokens, []),
      source: Map.get(si, :source, :user),
      # If Core's pre-attached reply is missing, the LiveView planner must
      # retain its typed event frame. Dropping it makes a two-city comparison
      # look like generic chat and prevents its evidence lookup.
      symbolic_frame: Map.get(si, :symbolic_frame),
      # A fallback planner must receive the same grammatical proof that
      # Core.Response.Attach uses. Otherwise a valid event is silently
      # downgraded to LLM prose and the durable memory write is skipped.
      sentence: Map.get(si, :sentence),
      sentence_signatures: Map.get(si, :sentence_signatures),
      provisional_interpretation: Map.get(si, :provisional_interpretation),
      discourse_reference: Map.get(si, :discourse_reference),
      episodic_candidates: Map.get(si, :episodic_candidates),
      lifg_choices: Map.get(si, :lifg_choices),
      atl_slate: Map.get(si, :atl_slate),
      active_cells: Map.get(si, :active_cells),
      comprehension: Map.get(si, :comprehension),
      wm_context: Map.get(si, :wm_context),
      lexical_constructions: Map.get(si, :lexical_constructions),
      sentence_meaning: Map.get(si, :sentence_meaning),
      turn_context: Core.Response.Context.from_si(si)
    }

    # Prefer the response already attached by Core.resolve_input/2; otherwise fall back to planner.
    {tone, reply_text, meta} =
      cond do
        is_binary(Map.get(si, :response_text)) and Map.get(si, :response_text) != "" ->
          {
            Map.get(si, :response_tone, :warm),
            Map.get(si, :response_text),
            Map.get(si, :response_meta, %{})
          }

        Code.ensure_loaded?(Response) and function_exported?(Response, :plan, 2) ->
          # A missing preattached response must not reopen the legacy memory
          # fallback for a terminal Phase 3 question.
          FinitePastResponseGate.route(si_like,
            [finite_past_response_arbitration?: finite_past_chat_enabled?()],
            fn -> Response.plan(si_like, mood) end)

        true ->
          {nil, format_si_reply(si), %{}}
      end

    visible = reply_text
    senses_selected = build_senses_selected(si, visible)

    explain_text =
      join_blocks([
        visible,
        lexical_tail,
        get_in(meta || %{}, [:explanation, :text])
      ])

    %{
      text: visible,
      tone: tone,
      meta: meta,
      si: Map.put(si, :text, user_text),
      symbolic_frame: Map.get(si, :symbolic_frame),
      selected_action: Map.get(si, :selected_action),
      action_candidates: Map.get(si, :action_candidates),
      action_meta: Map.get(si, :action_meta),
      senses_selected: senses_selected,
      explain_text: explain_text,
      mods: MoodBadge.build(meta)
    }
  end

  defp map_get(map, key, default \\ nil)

  defp map_get(map, key, default) when is_map(map) and is_atom(key) do
    Map.get(map, key, Map.get(map, Atom.to_string(key), default))
  end

  defp map_get(_, _, default), do: default

  defp build_lexical_tail(si) do
    tokens = Map.get(si, :tokens)
    token_structs = Map.get(si, :token_structs)

    token_count =
      cond do
        is_list(tokens) and tokens != [] -> length(tokens)
        is_list(token_structs) -> length(token_structs)
        true -> 0
      end

    max_items =
      cond do
        token_count <= 0 -> 3
        token_count <= 4 -> token_count
        true -> 3
      end

    if max_items > 0 and
         Code.ensure_loaded?(LexicalExplain) and
         function_exported?(LexicalExplain, :from_si, 2) do
      LexicalExplain.from_si(si, max_items: max_items)
    else
      ""
    end
  end

  defp mood_from_si(si) when is_map(si) do
    case Map.get(si, :mood) do
      %{} = m -> m
      _ -> %{}
    end
  end

  defp join_blocks(blocks) when is_list(blocks) do
    blocks
    |> Enum.map(fn
      nil -> ""
      v -> to_string(v)
    end)
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.join("\n\n")
  end

  # ─────────────────────────────────────────────────────────────────────────────
  # Senses Selected builder (NO Db calls; respects db <- brain <- core <- web)
  # ─────────────────────────────────────────────────────────────────────────────

  defp build_senses_selected(%{} = si, reply_text) do
    # Real LIFG selections win over any heuristic derived from response prose.
    # Do not replace the exact dictionary evidence with an invented phrase ID
    # just because an LLM sentence mentions a film, book, or reference.
    case build_token_senses_selected(si) do
      [_ | _] = senses -> senses
      [] ->
        case phrase_reference_sense(si, reply_text) do
          nil -> []
          hint -> [hint]
        end
    end
  end

  defp build_token_senses_selected(%{} = si) do
    raw_choices = Map.get(si, :lifg_choices, []) || []
    cells = si_cells(si) ++ candidate_cells_from_si(si) ++ db_cells_for_choices(raw_choices)
    sense_glossary = build_sense_glossary(si, raw_choices, cells)
    choices = explainable_choices(raw_choices, cells, sense_glossary)

    {items, _seen} =
      Enum.reduce(choices, {[], MapSet.new()}, fn ch, {acc, seen} ->
        tok_idx = ch[:token_index] || ch[:tok_index] || ch[:index]

        id = selected_choice_id(ch)
        pos = display_pos(ch)
        src = ch[:src] || ch[:source]
        score = ch[:score]

        lemma = ch[:lemma] || ch[:token] || ch[:surface] || ""

        surface =
          ch[:surface] ||
            ch[:raw_phrase] ||
            ch[:token_phrase] ||
            lemma

        alt_ids = List.wrap(ch[:alt_ids])
        key = {tok_idx, id, pos, src, surface, lemma}

        if MapSet.member?(seen, key) do
          {acc, seen}
        else
          label =
            [
              safe_str(surface),
              " → ",
              safe_str(lemma),
              " pos=",
              safe_str(pos),
              " src=",
              safe_str(src),
              " score=",
              fmt_score(score)
            ]
            |> IO.iodata_to_binary()
            |> String.trim()

          # Exact selected-sense evidence is authoritative. Contextual and
          # generated text are presentation fallbacks only.
          defn =
            first_present([
              definition_for_choice(ch, cells),
              candidate_definition_from_si(si, ch),
              glossary_field(sense_glossary, ch, :definition),
              contextual_definition_for_choice(ch),
              generated_definition(ch)
            ])

          ex =
            first_present([
              example_for_choice(ch, cells),
              candidate_example_from_si(si, ch),
              glossary_field(sense_glossary, ch, :example),
              contextual_example_for_choice(ch)
            ])

          item = %{
            token_index: tok_idx,
            id: id,
            alt_ids: alt_ids,
            label: label,
            definition: defn,
            example: ex
          }

          {[item | acc], MapSet.put(seen, key)}
        end
      end)

    items
    |> Enum.reverse()
    |> Enum.take(@senses_modal_limit)
  end

  defp explainable_choices(choices, cells, sense_glossary) when is_list(choices) do
    choices
    |> Enum.reject(&suppress_explain_choice?(&1, cells, sense_glossary))
  end

  defp explainable_choices(_, _, _), do: []

  defp suppress_explain_choice?(choice, cells, sense_glossary) when is_map(choice) do
    generated_only? = stored_definition_for_choice(choice, cells, sense_glossary) == ""

    (phrase_choice?(choice) and low_confidence_choice?(choice) and generated_only?) or
      (closed_class_choice?(choice) and generated_only?)
  end

  defp suppress_explain_choice?(_, _, _), do: true

  defp stored_definition_for_choice(choice, cells, sense_glossary) do
    first_present([
      definition_for_choice(choice, cells),
      glossary_field(sense_glossary, choice, :definition)
    ])
  end

  defp phrase_reference_sense(%{} = si, reply_text) do
    sentence = Map.get(si, :sentence) || Map.get(si, "sentence") || ""
    phrase = sentence |> to_string() |> String.replace(~r/\s+/u, " ") |> String.trim()

    cond do
      phrase == "" ->
        nil

      reference_reply?(reply_text) ->
        %{
          token_index: 0,
          id: "#{String.downcase(phrase)}|phrase|reference",
          alt_ids: [],
          label: "#{phrase} → #{phrase} pos=phrase src=reply-reference score=1.00",
          definition: reference_definition(phrase, reply_text),
          example: ""
        }

      true ->
        nil
    end
  end

  defp phrase_reference_sense(_, _), do: nil

  defp reference_reply?(reply_text) when is_binary(reply_text) do
    text = String.downcase(reply_text)

    String.contains?(text, "reference to") or
      String.contains?(text, "film") or
      String.contains?(text, "movie") or
      String.contains?(text, "book") or
      String.contains?(text, "song") or
      String.contains?(text, "album") or
      String.contains?(text, "title")
  end

  defp reference_reply?(_), do: false

  defp reference_definition(phrase, reply_text) do
    kind =
      reply_text
      |> to_string()
      |> String.downcase()
      |> cond_kind()

    "Recognized as a #{kind} reference/title phrase: \"#{phrase}\". Interpreted as one named reference, not as separate word senses."
  end

  defp cond_kind(text) do
    cond do
      String.contains?(text, "film") or String.contains?(text, "movie") -> "film"
      String.contains?(text, "book") -> "book"
      String.contains?(text, "song") -> "song"
      String.contains?(text, "album") -> "album"
      true -> "cultural"
    end
  end

  defp si_cells(si) do
    Map.get(si, :active_cells, Map.get(si, :cells, [])) || []
  end

  defp candidate_cells_from_si(%{} = si) do
    si
    |> sense_candidate_values()
    |> Enum.map(&candidate_to_cell/1)
    |> Enum.reject(&(&1 == %{}))
  end

  defp sense_candidate_values(%{} = si) do
    case Map.get(si, :sense_candidates) || Map.get(si, "sense_candidates") || %{} do
      %{} = sc ->
        sc
        |> Enum.flat_map(fn
          {_key, values} when is_list(values) -> values
          {_key, value} -> List.wrap(value)
        end)
        |> Enum.filter(&is_map/1)

      values when is_list(values) ->
        Enum.filter(values, &is_map/1)

      _ ->
        []
    end
  end

  defp candidate_to_cell(candidate) when is_map(candidate) do
    id = cand_get(candidate, :id) || cand_get(candidate, :chosen_id)
    norm = cand_get(candidate, :norm) || cand_get(candidate, :lemma) || cand_get(candidate, :word)

    %{}
    |> maybe_put_nonblank(:id, id)
    |> maybe_put_nonblank(
      :word,
      cand_get(candidate, :word) || cand_get(candidate, :surface) || norm
    )
    |> maybe_put_nonblank(:norm, norm || id_norm(id))
    |> maybe_put_nonblank(:pos, cand_get(candidate, :pos) || pos_from_id(id))
    |> maybe_put_nonblank(:definition, candidate_definition(candidate))
    |> maybe_put_nonblank(:example, candidate_example(candidate))
  end

  defp candidate_to_cell(_), do: %{}

  # ─────────────────────────────────────────────────────────────────────────────
  # Candidate field lookups from si.sense_candidates
  # ─────────────────────────────────────────────────────────────────────────────

  defp candidate_definition_from_si(%{} = si, choice),
    do: candidate_field_from_si(si, choice, [:definition, :def, :gloss, :meaning])

  defp candidate_definition_from_si(_, _), do: ""

  defp candidate_example_from_si(%{} = si, choice),
    do: candidate_field_from_si(si, choice, [:example, :ex, :usage, :sample])

  defp candidate_example_from_si(_, _), do: ""

  defp candidate_field_from_si(%{} = si, choice, keys) when is_list(keys) do
    sc = Map.get(si, :sense_candidates) || Map.get(si, "sense_candidates") || %{}
    selected_id = selected_choice_id(choice)
    tok_idx = choice[:token_index] || choice[:tok_index] || choice[:index]

    by_tok =
      case tok_idx do
        nil ->
          []

        i ->
          Map.get(sc, i) ||
            Map.get(sc, Integer.to_string(i)) ||
            Map.get(sc, to_string(i)) ||
            []
      end

    candidates =
      if is_list(by_tok) and by_tok != [] do
        by_tok
      else
        sc
        |> Enum.flat_map(fn
          {_k, values} when is_list(values) -> values
          _ -> []
        end)
      end

    cand =
      if is_binary(selected_id) do
        Enum.find(candidates, fn candidate ->
          candidate_id = cand_get(candidate, :id) || cand_get(candidate, :chosen_id)
          candidate_id == selected_id
        end)
      end

    keys
    |> Enum.find_value(fn key -> cand_get(cand, key) end)
    |> Kernel.||("")
    |> to_string()
    |> gloss()
  end

  defp cand_get(map, key) when is_map(map) and is_atom(key) do
    Map.get(map, key) || Map.get(map, Atom.to_string(key))
  end

  defp cand_get(map, key) when is_map(map), do: Map.get(map, key)
  defp cand_get(_, _), do: nil

  defp candidate_definition(candidate) when is_map(candidate) do
    candidate
    |> candidate_field([:definition, :def, :gloss, :meaning])
    |> gloss()
  end

  defp candidate_example(candidate) when is_map(candidate) do
    candidate
    |> candidate_field([:example, :ex, :usage, :sample])
    |> gloss()
  end

  defp candidate_field(candidate, keys) when is_map(candidate) do
    Enum.find_value(keys, fn key -> cand_get(candidate, key) end)
  end

  defp display_pos(choice) when is_map(choice) do
    choice[:pos] ||
      choice[:chosen_pos] ||
      contextual_pos_for_choice(choice)
  end

  defp display_pos(_), do: nil

  defp contextual_definition_for_choice(choice) when is_map(choice) do
    case primary_choice_norm(choice) do
      "trying" ->
        "Attempting or making an effort to do something."

      "try" ->
        "To attempt or make an effort to do something."

      "why" ->
        "Interrogative word used to ask for a reason or cause."

      "i" ->
        "First-person singular pronoun; speaker self-reference."

      "me" ->
        "First-person singular pronoun referring to the speaker as object."

      "to" ->
        "Function word marking an infinitive verb or direction toward something."

      "and" ->
        "Coordinating conjunction linking clauses, phrases, or items."

      "now" ->
        "Temporal adverb meaning at the present time."

      "do" ->
        "Auxiliary verb used to form a question, negation, or emphasis."

      "does" ->
        "Auxiliary verb used to form a question, negation, or emphasis."

      "did" ->
        "Auxiliary verb used to form a question, negation, or emphasis."

      "been" ->
        "Past participle of be used as an auxiliary in verb phrases."

      "have" ->
        "Auxiliary or main verb used to mark possession, experience, or perfect tense."

      "can" ->
        "Modal auxiliary marking ability, possibility, or permission."

      "cannot" ->
        "Negative modal auxiliary meaning can not; marks inability or impossibility."

      "can't" ->
        "Contraction of cannot; negative modal auxiliary marking inability."

      "not" ->
        "Negation particle marking that a proposition or verb phrase is negative."

      "having" ->
        "Present participle of have, often used in verb phrases such as having trouble."

      "able" ->
        "Adjective meaning having the capacity or ability to do something."

      "forgot" ->
        "Past-tense action of forgetting or failing to remember."

      "sleep" ->
        "To rest in a state of reduced consciousness; also the state of such rest."

      "sleeping" ->
        "Resting in a state of reduced consciousness."

      "quetiapine" ->
        "Medication entity; an antipsychotic medicine often discussed in dosing or missed-dose contexts."

      "medication" ->
        "Medicine or treatment substance taken for health reasons."

      "make" ->
        "To create, cause, produce, or bring something about."

      "makes" ->
        "Creates, causes, produces, or brings something about."

      "made" ->
        "Created, caused, produced, or brought about."

      "my" ->
        "Possessive determiner meaning belonging to or associated with the speaker."

      "you" ->
        "Second-person pronoun referring to the person or people being addressed."

      "your" ->
        "Possessive determiner meaning belonging to or associated with the person addressed."

      "bury" ->
        "To put, hide, or cover something under earth or another material."

      "buries" ->
        "To put, hide, or cover something under earth or another material."

      "buried" ->
        "Put, hidden, or covered under earth or another material."

      "poop" ->
        "Feces, or to defecate; the everyday bodily-waste sense."

      "poops" ->
        "Feces, or defecates; the everyday bodily-waste sense."

      "better" ->
        "More good, useful, suitable, healthy, or desirable than before."

      _ ->
        ""
    end
  end

  defp contextual_definition_for_choice(_), do: ""

  defp contextual_example_for_choice(choice) when is_map(choice) do
    case primary_choice_norm(choice) do
      "i" -> "I forgot my medication."
      "my" -> "I forgot my medication."
      "and" -> "I forgot my medication and I cannot sleep."
      "now" -> "Now I cannot sleep."
      "can" -> "I can sleep."
      "cannot" -> "I cannot sleep."
      "can't" -> "I can't sleep."
      "not" -> "I can not sleep."
      "quetiapine" -> "I forgot my quetiapine."
      _ -> ""
    end
  end

  defp contextual_example_for_choice(_), do: ""

  defp contextual_pos_for_choice(choice) when is_map(choice) do
    case primary_choice_norm(choice) do
      norm when norm in ["trying", "try"] -> "verb"
      "why" -> "interrogative"
      "i" -> "pronoun"
      "me" -> "pronoun"
      "to" -> "particle/preposition"
      "and" -> "conjunction"
      "now" -> "adverb"
      norm when norm in ["do", "does", "did", "been", "have", "can", "cannot", "can't"] -> "aux"
      "not" -> "particle"
      "having" -> "verb"
      "able" -> "adjective"
      "forgot" -> "verb"
      norm when norm in ["sleep", "sleeping"] -> "verb/noun"
      "quetiapine" -> "medication"
      "medication" -> "noun"
      norm when norm in ["make", "makes", "made"] -> "verb"
      "my" -> "possessive"
      norm when norm in ["you", "your"] -> "pronoun"
      norm when norm in ["bury", "buries", "buried"] -> "verb"
      norm when norm in ["poop", "poops"] -> "noun/verb"
      "better" -> "adjective/adverb"
      _ -> nil
    end
  end

  defp primary_choice_norm(choice) when is_map(choice) do
    choice
    |> choice_norms()
    |> List.first()
    |> Kernel.||("")
  end

  defp phrase_choice?(choice) when is_map(choice) do
    id = selected_choice_id(choice)
    pos = safe_str(choice[:pos] || choice[:chosen_pos])

    phrase_text =
      choice[:surface] ||
        choice[:raw_phrase] ||
        choice[:token_phrase] ||
        choice[:lemma] ||
        choice[:token]

    String.downcase(pos) == "phrase" or
      (is_binary(id) and String.contains?(id, "|phrase")) or
      word_count(phrase_text) > 1
  end

  defp low_confidence_choice?(choice) when is_map(choice) do
    case numeric_score(choice[:score]) do
      nil -> false
      score -> score < 0.5
    end
  end

  defp closed_class_choice?(choice) when is_map(choice) do
    pos =
      choice[:pos] ||
        choice[:chosen_pos] ||
        pos_from_id(selected_choice_id(choice))

    norm =
      choice
      |> choice_norms()
      |> List.first()

    safe_str(pos) in ["det", "determiner", "article", "prep", "preposition", "conj", "particle"] or
      norm in ["the", "a", "an", "of", "to", "in", "on", "at", "by", "for", "and", "or"]
  end

  # The selected exact sense is authoritative for gloss presentation.
  # Alternative IDs are useful for ranking/debugging, but must never donate
  # a definition or example to the selected sense.
  defp selected_choice_id(choice) when is_map(choice) do
    choice[:chosen_id] || choice[:id]
  end

  defp selected_choice_id(_), do: nil

  defp exact_choice_ids(choice) when is_map(choice) do
    [choice[:chosen_id], choice[:id]]
    |> Enum.filter(&(is_binary(&1) and String.trim(&1) != ""))
    |> Enum.uniq()
  end

  defp exact_choice_ids(_), do: []

  defp choice_norms(choice) when is_map(choice) do
    norms =
      [
        choice[:norm],
        choice[:lemma],
        choice[:token],
        choice[:surface],
        choice[:raw_phrase],
        choice[:token_phrase]
      ]
      |> Enum.map(&norm_text/1)
      |> Enum.reject(&(&1 == ""))
      |> Enum.uniq()

    if norms == [] do
      choice
      |> selected_choice_id()
      |> id_norm()
      |> norm_text()
      |> case do
        "" -> []
        norm -> [norm]
      end
    else
      norms
    end
  end

  defp choice_norms(_), do: []

  defp word_count(value) do
    value
    |> norm_text()
    |> case do
      "" -> 0
      text -> text |> String.split(" ") |> length()
    end
  end

  defp numeric_score(nil), do: nil
  defp numeric_score(score) when is_number(score), do: score

  defp numeric_score(score) when is_binary(score) do
    case Float.parse(String.trim(score)) do
      {parsed, ""} -> parsed
      _ -> nil
    end
  end

  defp numeric_score(_), do: nil

  # ─────────────────────────────────────────────────────────────────────────────
  # Exact-sense definition/example resolution
  # ─────────────────────────────────────────────────────────────────────────────

  defp definition_for_choice(choice, cells) do
    by_id = index_cells_by_id(cells)
    id = selected_choice_id(choice)

    exact =
      if is_binary(id) do
        by_id
        |> Map.get(id)
        |> cell_def()
        |> gloss()
      else
        ""
      end

    direct =
      choice[:definition] ||
        choice[:def] ||
        choice[:gloss] ||
        choice[:meaning]

    first_present([
      exact,
      gloss(direct)
    ])
  end

  defp db_cells_for_choices(choices) when is_list(choices) do
    {ids, norms} =
      Enum.reduce(choices, {[], []}, fn choice, {ids_acc, norms_acc} ->
        exact_ids = exact_choice_ids(choice)

        if exact_ids == [] do
          {ids_acc, choice_norms(choice) ++ norms_acc}
        else
          {exact_ids ++ ids_acc, norms_acc}
        end
      end)

    BrainRuntime.brain_cells_for_choices(
      Enum.uniq(ids),
      Enum.uniq(norms)
    )
  end

  defp db_cells_for_choices(_), do: []

  defp build_sense_glossary(%{} = si, choices, cells) do
    sense_candidate_values(si)
    |> Kernel.++(List.wrap(choices))
    |> Kernel.++(List.wrap(cells))
    |> Enum.reduce(%{}, fn source, acc ->
      defn = source_definition(source)
      ex = source_example(source)

      if defn == "" and ex == "" do
        acc
      else
        source
        |> source_keys()
        |> Enum.reduce(acc, fn key, acc2 ->
          Map.update(acc2, key, %{definition: defn, example: ex}, fn old ->
            %{
              definition: first_present([old.definition, defn]),
              example: first_present([old.example, ex])
            }
          end)
        end)
      end
    end)
  end

  defp build_sense_glossary(_, _, _), do: %{}

  defp glossary_field(glossary, choice, field) when is_map(glossary) and is_map(choice) do
    choice
    |> choice_lookup_keys()
    |> Enum.find_value("", fn key ->
      case Map.get(glossary, key) do
        %{^field => value} when is_binary(value) and value != "" -> value
        _ -> nil
      end
    end)
  end

  defp glossary_field(_, _, _), do: ""

  defp source_keys(source) when is_map(source) do
    id = cand_get(source, :id) || cand_get(source, :chosen_id)

    case id do
      id when is_binary(id) and id != "" -> [{:id, id}]
      _ -> []
    end
  end

  defp source_keys(_), do: []

  defp choice_lookup_keys(choice) when is_map(choice) do
    choice
    |> exact_choice_ids()
    |> Enum.map(&{:id, &1})
  end

  defp source_definition(source) when is_map(source) do
    source
    |> candidate_field([:definition, :def, :gloss, :meaning])
    |> gloss()
  end

  defp source_definition(_), do: ""

  defp source_example(source) when is_map(source) do
    source
    |> candidate_field([:example, :ex, :usage, :sample])
    |> gloss()
  end

  defp source_example(_), do: ""

  defp generated_definition(choice) when is_map(choice) do
    lemma =
      choice[:lemma] ||
        choice[:token] ||
        choice[:surface] ||
        id_norm(selected_choice_id(choice))

    pos = choice[:pos] || choice[:chosen_pos] || pos_from_id(selected_choice_id(choice))
    lemma = norm_text(lemma)
    pos = safe_str(pos)

    cond do
      lemma == "" ->
        "Selected lexical sense from context; no stored dictionary gloss is attached yet."

      pos != "" ->
        "Context selected \"#{lemma}\" as a #{pos} sense, but no stored dictionary gloss is attached yet."

      true ->
        "Context selected the lexical sense for \"#{lemma}\", but no stored dictionary gloss is attached yet."
    end
  end

  defp generated_definition(_),
    do: "Selected lexical sense from context; no stored dictionary gloss is attached yet."

  defp example_for_choice(choice, cells) do
    by_id = index_cells_by_id(cells)
    id = selected_choice_id(choice)

    exact =
      if is_binary(id) do
        by_id
        |> Map.get(id)
        |> cell_ex()
        |> gloss()
      else
        ""
      end

    direct =
      choice[:example] ||
        choice[:ex] ||
        choice[:usage] ||
        choice[:sample]

    first_present([
      exact,
      gloss(direct)
    ])
  end

  defp index_cells_by_id(cells) do
    Enum.reduce(cells || [], %{}, fn c, acc ->
      case cell_id(c) do
        nil -> acc
        id -> Map.put(acc, id, c)
      end
    end)
  end

  defp cell_id(c) when is_map(c) do
    case Map.get(c, :id) || Map.get(c, "id") do
      id when is_binary(id) -> id
      _ -> nil
    end
  end

  defp cell_id(_), do: nil

  defp id_norm(nil), do: nil
  defp id_norm(id) when is_binary(id), do: id |> String.split("|") |> List.first()

  defp pos_from_id(id) when is_binary(id) do
    case String.split(id, "|") do
      [_lemma, pos | _] -> pos
      _ -> nil
    end
  end

  defp pos_from_id(_), do: nil

  defp cell_def(c) when is_map(c) do
    Map.get(c, :definition) ||
      Map.get(c, "definition") ||
      Map.get(c, :def) ||
      Map.get(c, "def") ||
      Map.get(c, :gloss) ||
      Map.get(c, "gloss")
  end

  defp cell_def(_), do: nil

  defp cell_ex(c) when is_map(c) do
    Map.get(c, :example) ||
      Map.get(c, "example") ||
      Map.get(c, :ex) ||
      Map.get(c, "ex") ||
      Map.get(c, :usage) ||
      Map.get(c, "usage") ||
      Map.get(c, :sample) ||
      Map.get(c, "sample")
  end

  defp cell_ex(_), do: nil

  # ─────────────────────────────────────────────────────────────────────────────
  # Formatting / debug
  # ─────────────────────────────────────────────────────────────────────────────

  defp format_si_reply(si) do
    tokens = Map.get(si, :tokens, [])
    cells = si_cells(si)
    choices = Map.get(si, :lifg_choices, [])

    token_preview =
      tokens
      |> Enum.take(6)
      |> Enum.map(fn
        %{phrase: p} -> p
        p when is_binary(p) -> p
        _ -> "<?>"
      end)
      |> Enum.join(", ")

    choices_preview =
      choices
      |> Enum.take(@choice_preview_limit)
      |> Enum.map(&format_choice_with_def(&1, cells))
      |> Enum.reject(&(&1 in [nil, ""]))
      |> Enum.join(", ")

    base =
      "Got it. tokens=#{length(tokens)}, cells=#{length(cells)}, lifg=#{length(choices)}" <>
        " · src=#{inspect(Map.get(si, :source))}" <>
        if(token_preview != "", do: " · [#{token_preview}]", else: "")

    if choices_preview == "" do
      base
    else
      base <> " · choices: [#{choices_preview}]"
    end
  end

  defp format_choice_with_def(choice, cells) do
    lemma = choice[:lemma] || choice[:token] || ""
    id = selected_choice_id(choice)
    score = fmt_score(choice[:score])

    alt =
      case choice[:alt_ids] do
        [a | _] -> " ; alt " <> short_id(a)
        _ -> ""
      end

    defn = definition_for_choice(choice, cells)
    head = "#{lemma}→#{short_id(id)}(#{score}#{alt})"
    if defn == "", do: head, else: head <> " — " <> defn
  end

  # ─────────────────────────────────────────────────────────────────────────────
  # General utilities
  # ─────────────────────────────────────────────────────────────────────────────

  defp sanitize_user_text(text) do
    text
    |> to_string()
    |> String.replace(~r/\r\n?/, "\n")
    |> String.replace(~r/[ \t]+(\n)/, "\\1")
    |> String.replace(~r/\n{3,}/, "\n\n")
    |> String.trim()
  end

  defp to_bot_reply({_, %{text: _} = reply}), do: reply
  defp to_bot_reply(%{text: _} = reply), do: reply
  defp to_bot_reply(text) when is_binary(text), do: %{text: text}
  defp to_bot_reply(other), do: %{text: inspect(other)}

  defp enforce_identity_reply(%{} = reply) do
    si = Map.get(reply, :si, %{})

    user_text =
      case user_text_from_si(si) do
        text when is_binary(text) and text != "" ->
          text

        _ ->
          if identity_reply_needs_memory?(Map.get(reply, :text)),
            do: "what is my name?",
            else: nil
      end

    with true <- is_binary(user_text) and user_text != "",
         true <- Code.ensure_loaded?(Response) and function_exported?(Response, :memory_reply, 1),
         {tone, text, meta} <-
           Response.memory_reply(%{
             intent: :unknown,
             confidence: 1.0,
             text: user_text,
             session_id: map_get(si, :session_id),
             source: :user
           }),
         true <- map_get(meta, :action) == :identity do
      reply
      |> Map.put(:text, text)
      |> Map.put(:tone, tone)
      |> Map.put(:meta, meta)
      |> Map.put(:explain_text, text)
    else
      _ -> reply
    end
  end

  defp enforce_identity_reply(%{} = reply, fallback_user_text)
       when is_binary(fallback_user_text) do
    si =
      reply
      |> Map.get(:si, %{})
      |> case do
        %{} = si -> Map.put_new(si, :text, fallback_user_text)
        _ -> %{text: fallback_user_text}
      end

    reply
    |> Map.put(:si, si)
    |> enforce_identity_reply()
  end

  defp enforce_identity_reply(reply, _fallback_user_text), do: reply

  defp user_text_from_si(%{} = si), do: map_get(si, :text) || map_get(si, :sentence)
  defp user_text_from_si(_si), do: nil

  defp sanitize_cached_messages(messages) when is_list(messages) do
    {messages, _previous_user_text} =
      Enum.map_reduce(messages, nil, fn message, previous_user_text ->
        sanitized = sanitize_cached_message(message, previous_user_text)

        next_user_text =
          case sanitized do
            %{role: :user, text: text} when is_binary(text) -> text
            _ -> previous_user_text
          end

        {sanitized, next_user_text}
      end)

    messages
  end

  defp sanitize_cached_messages(_), do: []

  defp sanitize_cached_message(%{role: :assistant, text: text} = message, previous_user_text)
       when is_binary(text) and is_binary(previous_user_text) do
    cond do
      cached_identity_reply_needs_memory?(text, previous_user_text) ->
        rewrite_cached_identity_message(message, previous_user_text)

      true ->
        sanitize_identity_leak_message(message)
    end
  end

  defp sanitize_cached_message(message, _previous_user_text),
    do: sanitize_identity_leak_message(message)

  defp cached_identity_reply_needs_memory?(assistant_text, user_text) do
    identity_reply_needs_memory?(assistant_text) and
      Code.ensure_loaded?(Response) and
      function_exported?(Response, :memory_reply, 1) and
      Code.ensure_loaded?(Core.Response.Memory) and
      function_exported?(Core.Response.Memory, :asking_for_user_name?, 1) and
      Core.Response.Memory.asking_for_user_name?(user_text)
  end

  defp rewrite_cached_identity_message(message, user_text) do
    session_id = map_get(message, :session_id)

    case deterministic_identity_reply(user_text, session_id) do
      {tone, reply_text, meta} ->
        message
        |> Map.put(:text, reply_text)
        |> Map.put(:tone, tone)
        |> Map.put(:meta, meta)
        |> Map.put(:explain_text, reply_text)

      nil ->
        sanitize_identity_leak_message(message)
    end
  end

  defp sanitize_identity_leak_message(%{role: :assistant, text: text} = message)
       when is_binary(text) do
    if assistant_identity_leak?(text) do
      case deterministic_identity_reply("what is my name?", map_get(message, :session_id)) do
        {tone, reply_text, meta} ->
          message
          |> Map.put(:text, reply_text)
          |> Map.put(:tone, tone)
          |> Map.put(:meta, meta)
          |> Map.put(:explain_text, reply_text)

        nil ->
          message
          |> Map.put(
            :text,
            "I don’t know your name yet—tell me “my name is …” and I’ll remember it."
          )
          |> Map.put(
            :explain_text,
            "I don’t know your name yet—tell me “my name is …” and I’ll remember it."
          )
      end
    else
      message
    end
  end

  defp sanitize_identity_leak_message(message), do: message

  defp identity_reply_needs_memory?(text) when is_binary(text) do
    assistant_identity_leak?(text) or assistant_name_question_echo?(text)
  end

  defp identity_reply_needs_memory?(_text), do: false

  defp assistant_identity_leak?(text) when is_binary(text) do
    Regex.match?(~r/^\s*your\s+name\s+is\s+symbrella\.?\s*$/iu, text)
  end

  defp assistant_name_question_echo?(text) when is_binary(text) do
    text
    |> String.replace(~r/^\s*(?:symbrella|assistant)\s*:\s*/iu, "")
    |> String.replace(~r/[^\p{L}\p{N}\s\?]/u, "")
    |> String.replace(~r/\s+/u, " ")
    |> String.trim()
    |> String.downcase()
    |> Kernel.in(["what is your name", "what is your name?"])
  end

  defp deterministic_identity_reply(user_text, session_id) do
    if Code.ensure_loaded?(Response) and function_exported?(Response, :memory_reply, 1) do
      case Response.memory_reply(%{
             intent: :unknown,
             confidence: 1.0,
             text: user_text,
             session_id: session_id,
             source: :user
           }) do
        {_, _, meta} = reply ->
          if map_get(meta, :action) == :identity, do: reply, else: nil

        _ ->
          nil
      end
    end
  end

  defp safe_str(nil), do: ""
  defp safe_str(v) when is_atom(v), do: Atom.to_string(v)
  defp safe_str(v) when is_binary(v), do: v
  defp safe_str(v), do: to_string(v)

  defp gloss(nil), do: ""
  defp gloss(""), do: ""

  defp gloss(str) when is_binary(str) do
    s = str |> String.replace(~r/\s+/u, " ") |> String.trim()

    if String.length(s) <= @def_char_limit do
      s
    else
      String.slice(s, 0, @def_char_limit) <> "…"
    end
  end

  defp gloss(other), do: other |> to_string() |> gloss()

  defp short_id(nil), do: "∅"
  defp short_id(id) when is_binary(id), do: id |> String.split("|") |> hd()

  defp fmt_score(nil), do: "—"
  defp fmt_score(s) when is_integer(s), do: Integer.to_string(s)
  defp fmt_score(s) when is_float(s), do: :erlang.float_to_binary(s, decimals: 2)

  defp fmt_score(s) when is_binary(s) do
    case Float.parse(String.trim(s)) do
      {f, _} -> :erlang.float_to_binary(f, decimals: 2)
      _ -> s
    end
  end

  defp fmt_score(s), do: to_string(s)

  defp norm_text(nil), do: ""

  defp norm_text(v) when is_binary(v),
    do: v |> String.downcase() |> String.replace(~r/\s+/u, " ") |> String.trim()

  defp norm_text(v),
    do: v |> to_string() |> String.downcase() |> String.replace(~r/\s+/u, " ") |> String.trim()

  defp first_present(list) when is_list(list) do
    list
    |> Enum.find("", fn v -> is_binary(v) and String.trim(v) != "" end)
  end

  defp maybe_put_nonblank(map, _key, nil), do: map

  defp maybe_put_nonblank(map, key, value) when is_binary(value) do
    if String.trim(value) == "", do: map, else: Map.put(map, key, value)
  end

  defp maybe_put_nonblank(map, key, value), do: Map.put(map, key, value)
end
