defmodule SymbrellaWeb.ChatLive.HTML do
  @moduledoc """
  Presentation for the chat LiveView (HomeLive). Pure HEEx & helpers only.

  Modal UX is implemented in `SymbrellaWeb.HomeLive.HTML.Modal`.
  This module delegates `explain_payload_for/1` for compatibility with callers.
  """

  use SymbrellaWeb, :html

  alias SymbrellaWeb.HomeLive.HTML.Modal
  alias SymbrellaWeb.ChatLive.SourceLinks

  # ---------- components ----------

  # Assistant bubble: show ONLY main text (lexical tail is modal-only).
  attr :message, :map, required: true

  def assistant_text(assigns) do
    ~H"""
    <% text = to_string(@message.text || "") %>
    <% {main, _extra} = split_lexical_tail(text) %>
    <% parts = SourceLinks.parts(main) %>

    <%!-- Render all parts as one escaped iodata value to preserve precise
          whitespace within citations and their surrounding prose. --%>
    <p class="whitespace-pre-wrap break-words">{inline_source_parts(parts)}</p>
    """
  end

  # Build escaped HTML as a single iodata value. HEEx template indentation
  # otherwise adds whitespace that is visible under whitespace-pre-wrap.
  # All dynamic text and attributes are escaped before the safe output is joined.
  defp inline_source_parts(parts) do
    iodata =
      Enum.map(parts, fn
        %{kind: :source} = part ->
          [
            "<a",
            safe_iodata(
              Phoenix.HTML.attributes_escape(
                href: part.url,
                target: "_blank",
                rel: "noopener noreferrer",
                class:
                  "inline-flex items-center gap-0.5 whitespace-nowrap align-baseline text-sm font-medium text-sky-400 underline underline-offset-2 hover:text-sky-300 focus-visible:outline focus-visible:outline-2 focus-visible:outline-sky-400",
                title: part.url
              )
            ),
            "><img",
            safe_iodata(
              Phoenix.HTML.attributes_escape(
                src: part.favicon,
                alt: "",
                "aria-hidden": "true",
                loading: "lazy",
                decoding: "async",
                referrerpolicy: "no-referrer",
                width: "14",
                height: "14",
                class: "inline-block size-3.5 shrink-0"
              )
            ),
            ">",
            safe_iodata(Phoenix.HTML.html_escape(part.label)),
            "</a>"
          ]

        %{kind: :text, text: text} ->
          safe_iodata(Phoenix.HTML.html_escape(text))
      end)

    Phoenix.HTML.raw(iodata)
  end

  defp safe_iodata({:safe, iodata}), do: iodata

  # Explain button (passes id + text as fallback)
  attr :msg_id, :string, required: true
  attr :text, :string, default: ""
  attr :mods, :map, default: %{}

  def assistant_actions(assigns) do
    ~H"""
    <div class="mt-2 flex flex-wrap items-center justify-end gap-2">
      <.neuromod_badge mods={@mods} />
      <button
        type="button"
        phx-click="explain_open"
        phx-value-id={@msg_id}
        phx-value-text={@text}
        class="rounded-xl border border-slate-800/60 bg-[var(--color-panel)] px-3 py-1.5 text-xs font-semibold opacity-80 hover:opacity-100"
      >
        Explain
      </button>
    </div>
    """
  end

  attr :mods, :map, default: %{}

  def neuromod_badge(assigns) do
    ~H"""
    <div
      :if={neuromod_available?(@mods)}
      class="flex flex-wrap items-center justify-end gap-1 text-[10px] leading-none text-slate-300"
      title={neuromod_title(@mods)}
      aria-label={neuromod_title(@mods)}
    >
      <span class="rounded-lg border border-slate-700/70 bg-slate-950/35 px-1.5 py-1">
        da {fmt_mod(raw_mod(@mods, :da))}
      </span>
      <span class="rounded-lg border border-slate-700/70 bg-slate-950/35 px-1.5 py-1">
        5ht {fmt_mod(raw_mod(@mods, :"5ht"))}
      </span>
      <span class="rounded-lg border border-slate-700/70 bg-slate-950/35 px-1.5 py-1">
        glu {fmt_mod(raw_mod(@mods, :glu))}
      </span>
      <span class="rounded-lg border border-slate-700/70 bg-slate-950/35 px-1.5 py-1">
        ne {fmt_mod(raw_mod(@mods, :ne))}
      </span>
    </div>
    """
  end

  # A single row in the message stream.
  attr :dom_id, :string, required: true
  attr :m, :map, required: true

  def message_row(assigns) do
    ~H"""
    <div id={@dom_id} class={row_class(@m)}>
      <div class={bubble_class(@m)}>
        <%= if @m.role == :assistant do %>
          <.assistant_text message={@m} />
          <.assistant_actions
            msg_id={message_id(@m, @dom_id)}
            text={to_string(@m.text || "")}
            mods={Map.get(@m, :mods, %{})}
          />
        <% else %>
          <p class="whitespace-pre-wrap">{@m.text}</p>
        <% end %>
      </div>
    </div>
    """
  end

  # ---------- public entry point ----------

  attr :streams, :any, required: true
  attr :bot_typing, :boolean, default: false
  attr :draft, :string, default: ""
  attr :explain_open?, :boolean, default: false
  attr :explain_payload, :map, default: %{}
  attr :flash, :map, default: %{}
  attr :current_scope, :map, default: nil
  attr :camera_preview?, :boolean, default: false

  def chat(assigns) do
    ~H"""
    <Layouts.app flash={@flash} current_scope={@current_scope}>
      <div
        id="chat-root"
        class={[
          "relative h-[100svh] min-h-[100svh] bg-[var(--color-bg)] text-[var(--color-text)]",
          @camera_preview? && "[--camera-offset:28svh] md:[--camera-offset:0px]"
        ]}
      >
        <!-- FIXED HEADER -->
        <header
          id="chat-header"
          phx-hook="HeaderSizer"
          class="fixed top-0 left-0 right-0 z-20 border-b border-slate-800/60 bg-[var(--color-bg)]/90 backdrop-blur"
        >
          <div class="mx-auto max-w-4xl w-full px-4 py-3 flex items-center justify-between">
            <h1 class="text-base sm:text-lg font-semibold">Symbrella · Chat</h1>
            <div class="text-xs opacity-70 hidden sm:block">LiveView</div>
          </div>
        </header>

        <aside
          :if={@camera_preview?}
          id="chat-camera-preview"
          phx-hook="CameraPreview"
          phx-update="ignore"
          class="absolute left-0 right-0 flex h-[28svh] flex-col border-b border-slate-800/60 bg-[var(--color-panel)] p-3 md:right-auto md:h-auto md:w-[40%] md:border-b-0 md:border-r"
          style="top: var(--hdr,56px); bottom: var(--ftr,72px);"
        >
          <h2 class="mb-2 text-sm font-semibold">Camera</h2>
          <div class="relative flex min-h-0 flex-1 items-center justify-center overflow-hidden rounded-xl bg-black">
            <img id="chat-camera-image" alt="Live camera feed" class="hidden h-full w-full object-contain" />
            <p id="chat-camera-status" class="absolute px-3 text-center text-sm text-white/75">Waiting for camera…</p>
          </div>
        </aside>

        <!-- MESSAGES -->
        <section
          id="messages"
          phx-hook="ScrollOnEvent"
          class={[
            "absolute left-0 right-0 overflow-y-auto scroll-smooth",
            @camera_preview? && "md:left-[40%]"
          ]}
          style="top: calc(var(--hdr,56px) + var(--camera-offset,0px)); bottom: var(--ftr,72px);"
        >
          <div class="mx-auto max-w-4xl w-full px-3 sm:px-4 py-4">
            <div id="message-list" phx-update="stream" class="space-y-3">
              <%= for {dom_id, m} <- @streams.messages do %>
                <.message_row dom_id={dom_id} m={m} />
              <% end %>
            </div>

            <%= if @bot_typing do %>
              <div id="typing" class="mt-3 flex justify-start">
                <div class="max-w-[85%] sm:max-w-[70%] rounded-2xl px-4 py-2 bg-[var(--color-panel)] border border-slate-800/60 shadow">
                  <span class="opacity-70">Symbrella is thinking…</span>
                </div>
              </div>
            <% end %>

            <div id="bottom"></div>
          </div>
        </section>

        <!-- COMPOSER -->
        <footer
          id="chat-composer"
          phx-hook="FooterSizer"
          class={[
            "fixed bottom-0 left-0 right-0 z-30 border-t border-slate-800/60 bg-[var(--color-bg)]/95 backdrop-blur",
            @camera_preview? && "md:left-[40%]"
          ]}
        >
          <div class="mx-auto max-w-4xl w-full px-3 sm:px-4 pt-2 pb-3">
            <form id="chat-form" phx-submit="send" class="flex items-end gap-2">
              <textarea
                id="chat-input"
                name="message"
                phx-hook="ChatInput"
                phx-input="update_draft"
                phx-debounce="200"
                rows="1"
                placeholder="Type a message… (Enter to send, Shift+Enter for newline)"
                class="flex-1 resize-none rounded-2xl border border-slate-800/60 bg-[var(--color-panel)] px-4 py-3 text-[15px] outline-none focus:ring-2 focus:ring-[var(--color-accent)]/40"
                disabled={@bot_typing}
                aria-busy={@bot_typing}
                autocomplete="off"
                autocapitalize="off"
                autocorrect="off"
                spellcheck="false"
              ><%= @draft %></textarea>

              <%= if @bot_typing do %>
                <button id="chat-stop" type="button" phx-click="stop" class="btn px-4 py-3 rounded-2xl shadow">
                  Stop
                </button>
              <% else %>
                <button id="chat-send" type="submit" class="btn px-4 py-3 rounded-2xl shadow">Send</button>
              <% end %>
            </form>
          </div>
        </footer>

        <!-- EXPLAIN MODAL (single full-width panel) -->
        <Modal.explain_modal open?={@explain_open?} payload={@explain_payload} />
      </div>
    </Layouts.app>
    """
  end

  # ---------- compatibility ----------

  defdelegate explain_payload_for(message), to: Modal
  defdelegate enrich_saved_payload(payload, si), to: Modal

  # ---------- helpers ----------

  defp row_class(m), do: if(m.role == :user, do: "flex justify-end", else: "flex justify-start")

  defp bubble_class(m) do
    if m.role == :user do
      "max-w-[85%] sm:max-w-[70%] rounded-2xl px-4 py-2 bg-sky-600/80 text-slate-50 shadow"
    else
      "max-w-[85%] sm:max-w-[70%] rounded-2xl px-4 py-2 bg-[var(--color-panel)] border border-slate-800/60 shadow"
    end
  end

  defp message_id(m, dom_id) do
    cond do
      is_binary(m[:id]) and m[:id] != "" -> m[:id]
      is_integer(m[:id]) -> Integer.to_string(m[:id])
      true -> dom_id
    end
  end

  # Keep this file lightweight: only used to hide the "By the way" tail in-bubble.
  defp split_lexical_tail(text) when is_binary(text) do
    needle = "By the way,"

    case :binary.match(text, needle) do
      {pos, _len} when is_integer(pos) and pos > 0 ->
        left = :binary.part(text, 0, pos) |> String.trim_trailing()
        right = :binary.part(text, pos, byte_size(text) - pos)
        {left, right}

      _ ->
        {text, nil}
    end
  end

  defp split_lexical_tail(other), do: {to_string(other), nil}

  defp neuromod_available?(mods) when is_map(mods) do
    levels = Map.get(mods, :levels, %{})
    mood = Map.get(mods, :mood, %{})
    Enum.any?([:da, :"5ht", :glu, :ne], &is_number(map_get(levels, &1))) or
      Enum.any?([:exploration, :inhibition, :vigilance, :plasticity], &is_number(map_get(mood, &1)))
  end

  defp neuromod_available?(_), do: false

  defp raw_mod(mods, key) when is_map(mods), do: mods |> Map.get(:levels, %{}) |> map_get(key)
  defp raw_mod(_, _), do: nil

  defp fmt_mod(value) when is_number(value), do: :erlang.float_to_binary(value * 1.0, decimals: 2)
  defp fmt_mod(_), do: "--"

  defp neuromod_title(mods) do
    mood = if is_map(mods), do: Map.get(mods, :mood, %{}), else: %{}
    pressure = if is_map(mods), do: map_get(mods, :pressure_label), else: nil

    [
      "Neuromodulators",
      "da=#{fmt_mod(raw_mod(mods, :da))}",
      "5ht=#{fmt_mod(raw_mod(mods, :"5ht"))}",
      "glu=#{fmt_mod(raw_mod(mods, :glu))}",
      "ne=#{fmt_mod(raw_mod(mods, :ne))}",
      "expl=#{fmt_mod(map_get(mood, :exploration))}",
      "inhib=#{fmt_mod(map_get(mood, :inhibition))}",
      "vigil=#{fmt_mod(map_get(mood, :vigilance))}",
      "plast=#{fmt_mod(map_get(mood, :plasticity))}",
      pressure && "pressure=#{pressure}"
    ]
    |> Enum.reject(&is_nil/1)
    |> Enum.join(" | ")
  end

  defp map_get(map, key, default \\ nil)

  defp map_get(map, key, default) when is_map(map) and is_atom(key) do
    Map.get(map, key, Map.get(map, Atom.to_string(key), default))
  end

  defp map_get(_, _, default), do: default
end
