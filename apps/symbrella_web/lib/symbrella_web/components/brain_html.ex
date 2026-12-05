# apps/symbrella_web/lib/symbrella_web/brain_html.ex
defmodule SymbrellaWeb.BrainHTML do
  @moduledoc """
  Presentation helpers for the Brain dashboard (HUD, status, mood, etc.).

  The primary surface (`brain/1`, `brain_header/1`, `brain_map/1`) now lives in
  `SymbrellaWeb.Components.Brain.Panels`. This module exposes reusable components
  and provides a compatibility delegate for `brain/1`.
  """

  use SymbrellaWeb, :html

  alias SymbrellaWeb.Components.Brain.Panels

  @doc """
  Delegates to `SymbrellaWeb.Components.Brain.Panels.brain/1`.
  """
  def brain(assigns), do: Panels.brain(assigns)

  # --- HUD row ---------------------------------------------------------------

  attr :clock, :map, default: %{}
  attr :intent, :map, default: %{}
  attr :mood, :map, default: %{derived: %{}}
  attr :auto, :any, default: false
  # region / brain snapshot (optional; used as fallback source)
  attr :snapshot, :any, default: nil
  # working memory summary (optional)
  attr :wm, :any, default: nil
  # attention/meta (optional; supports self-name hit)
  attr :attention, :any, default: nil
  # SelfPortrait snapshot (optional)
  attr :self_portrait, :any, default: nil
  attr :self_model, :any, default: nil

  def hud_row(assigns) do
    snap = assigns[:snapshot] || %{}

    clock =
      nonempty_map(assigns[:clock]) ||
        nonempty_map(mget(snap, :clock)) ||
        %{}

    intent =
      nonempty_map(assigns[:intent]) ||
        nonempty_map(mget(snap, :intent)) ||
        %{}

    # Prefer LiveView's :mood; fall back to snapshot.mood only if it's empty
    mood =
      case assigns[:mood] do
        %{} = m when map_size(m) > 0 ->
          m

        _ ->
          nonempty_map(mget(snap, :mood)) ||
            %{levels: %{}, derived: %{}, tone: :neutral}
      end

    # Support both shapes:
    #   - nested: mood.derived[:exploration]
    #   - flat:   mood[:exploration]
    expl = mood_val(mood, :exploration)
    inhib = mood_val(mood, :inhibition)
    vigil = mood_val(mood, :vigilance)
    plast = mood_val(mood, :plasticity)

    d = mget(mood, :derived) || %{}
    seq = mget(clock, :seq) || "—"
    hz = mget(clock, :hz) || "—"
    dtms = mget(clock, :dt_ms) || mget(clock, :dt) || "—"
    phi = mget(clock, :phi) || mget(clock, :phase) || "—"

    label =
      mget(intent, :label) ||
        mget(intent, :intent) ||
        mget(intent, :name) ||
        mget(intent, :type)

    kw =
      mget(intent, :keyword) ||
        mget(intent, :kw) ||
        mget(intent, :keyword_norm)

    src = mget(intent, :source) || mget(intent, :src)
    conf = mget(intent, :confidence) || mget(intent, :score) || mget(intent, :prob)

    # WM summary: allow passing wm directly or via snapshot.wm / snapshot.workspace / etc
    wm =
      nonempty_map(normalize_wm(assigns[:wm])) ||
        nonempty_map(normalize_wm(mget(snap, :wm))) ||
        %{}

    wm_size =
      mget(wm, :size) ||
        mget(wm, :count) ||
        mget(wm, :n)

    wm_cap =
      mget(wm, :capacity) ||
        mget(wm, :cap) ||
        mget(wm, :limit) ||
        mget(wm, :max)

    wm_ratio =
      cond do
        is_integer(wm_size) and is_integer(wm_cap) -> "#{wm_size}/#{wm_cap}"
        is_number(wm_size) and is_number(wm_cap) -> "#{wm_size}/#{wm_cap}"
        true -> "—/—"
      end

    attention =
      nonempty_map(assigns[:attention]) ||
        nonempty_map(mget(snap, :attention)) ||
        %{}

    self_match =
      mget_in(attention, [:self_name, :match]) ||
        mget_in(attention, [:self_name, :value]) ||
        mget_in(attention, [:self, :match]) ||
        mget_in(attention, [:self, :value]) ||
        mget_in(snap, [:attention, :self_name, :match]) ||
        mget_in(snap, [:attention, :self_name, :value])

    self_hit =
      truthy?(mget_in(attention, [:self_name, :hit?])) or
        truthy?(mget_in(attention, [:self_name, :hit])) or
        truthy?(mget_in(attention, [:self, :hit?])) or
        truthy?(mget_in(attention, [:self, :hit])) or
        self_hit?(snap) or
        truthy?(assigns[:self_hit])

    # SelfPortrait: prefer explicit assigns, fall back to snapshot.self_portrait
    sp =
      nonempty_map(assigns[:self_portrait]) ||
        nonempty_map(mget(snap, :self_portrait)) ||
        %{}

    sp_traits = mget(sp, :traits) || %{}
    sp_patterns = mget(sp, :patterns) || %{}

    sp_conf = mget(sp_traits, :confidence_baseline)
    sp_stab = mget(sp_traits, :stability)
    sp_cur = mget(sp_traits, :curiosity_bias)

    sp_bd = mget(sp_patterns, :boundary_drops) || 0
    sp_cg = mget(sp_patterns, :chargram_violations) || 0
    sp_no_mwe = mget(sp_patterns, :no_mwe_senses) || 0
    sp_lifg_gap = mget(sp_patterns, :lifg_payload_gaps) || 0
    sp_lifg_pos = mget(sp_patterns, :lifg_pos_anomalies) || 0

    show_self_portrait? =
      (is_map(sp_traits) and map_size(sp_traits) > 0) or
        (is_map(sp_patterns) and map_size(sp_patterns) > 0) or
        self_hit

    self_model =
      nonempty_map(assigns[:self_model]) ||
        nonempty_map(mget(snap, :self_model)) ||
        %{}

    sm_appraisal = mget(self_model, :last_appraisal) || %{}
    sm_lifg = mget(self_model, :last_lifg) || %{}
    sm_continuity = mget(self_model, :continuity) || %{}
    sm_goals = List.wrap(mget(self_model, :active_goals) || [])
    show_self_model? = map_size(self_model) > 0

    assigns =
      assigns
      |> assign(:seq, seq)
      |> assign(:hz, hz)
      |> assign(:dtms, dtms)
      |> assign(:phi, phi)
      |> assign(:label, label)
      |> assign(:kw, kw)
      |> assign(:src, src)
      |> assign(:conf, conf)
      |> assign(:d, d)
      |> assign(:expl, expl)
      |> assign(:inhib, inhib)
      |> assign(:vigil, vigil)
      |> assign(:plast, plast)
      |> assign(:auto_on, assigns[:auto] in [true, "on", "ON"])
      |> assign(:wm_ratio, wm_ratio)
      |> assign(:self_hit, self_hit)
      |> assign(:self_match, self_match)
      |> assign(:show_self_portrait, show_self_portrait?)
      |> assign(:sp_conf, sp_conf)
      |> assign(:sp_stab, sp_stab)
      |> assign(:sp_cur, sp_cur)
      |> assign(:sp_bd, sp_bd)
      |> assign(:sp_cg, sp_cg)
      |> assign(:sp_no_mwe, sp_no_mwe)
      |> assign(:sp_lifg_gap, sp_lifg_gap)
      |> assign(:sp_lifg_pos, sp_lifg_pos)
      |> assign(:show_self_model, show_self_model?)
      |> assign(:sm_conf, mget(self_model, :confidence))
      |> assign(:sm_uncertainty, mget(self_model, :uncertainty))
      |> assign(:sm_stability, mget(self_model, :stability))
      |> assign(:sm_vigilance, mget(self_model, :vigilance))
      |> assign(:sm_cognitive_load, mget(self_model, :cognitive_load))
      |> assign(:sm_goal_count, length(sm_goals))
      |> assign(:sm_appraisal_target, mget(mget(sm_appraisal, :evidence) || %{}, :target))
      |> assign(:sm_lifg_choices_count, mget(sm_lifg, :choices_count))
      |> assign(:sm_continuity_restored, truthy?(mget(sm_continuity, :reboot_restored?)))
      |> assign(:sm_continuity_degraded, truthy?(mget(sm_continuity, :degraded?)))
      |> assign(:sm_continuity_reason, mget(sm_continuity, :restore_reason))
      |> assign(:sm_continuity_snapshot_v, mget(sm_continuity, :source_snapshot_v))

    ~H"""
    <div class="flex flex-wrap items-center gap-2">
      <.chip>
        <span class="font-semibold">Clock</span>
        <span class="opacity-70">seq</span> {@seq}
        <span class="opacity-70">Hz</span> {fmt(@hz)}
        <span class="opacity-70">Δt</span> {@dtms}ms <span class="opacity-70">ϕ</span> {fmt(@phi)}
      </.chip>

      <.chip>
        <span class="font-semibold">Intent</span>
        <%= if is_binary(@label) do %>
          <code class="px-1">{@label}</code>
        <% else %>
          <span>—</span>
        <% end %>
        <%= if is_binary(@kw) do %>
          · {@kw}
        <% end %>
        <%= if is_number(@conf) do %>
          · {fmt_pct(@conf)}
        <% else %>
          · --
        <% end %>
        <%= if is_binary(@src) do %>
          <span class="opacity-60">( {@src} )</span>
        <% end %>
      </.chip>

      <.chip>
        <span class="font-semibold">Mood</span>
        Expl: {fmt(@expl)} · Inhib: {fmt(@inhib)} · Vigil: {fmt(@vigil)} · Plast: {fmt(@plast)}
      </.chip>

      <.chip>
        <span class="font-semibold">WM</span>
        <span class="font-mono">{@wm_ratio}</span>
      </.chip>

      <%= if @show_self_portrait do %>
        <.chip>
          <span class="font-semibold">Self</span>

          <%= if @self_hit and is_binary(@self_match) and @self_match != "" do %>
            <code class="px-1">{@self_match}</code>
          <% end %>
          · <span class="opacity-70">conf</span> {fmt(@sp_conf)} ·
          <span class="opacity-70">stab</span> {fmt(@sp_stab)} ·
          <span class="opacity-70">cur</span> {fmt(@sp_cur)} ·
          <span class="opacity-70">bd</span> {to_string(@sp_bd)} ·
          <span class="opacity-70">cg</span> {to_string(@sp_cg)} ·
          <span class="opacity-70">no_mwe</span> {to_string(@sp_no_mwe)} ·
          <span class="opacity-70">lifg_gap</span> {to_string(@sp_lifg_gap)}
        </.chip>
      <% end %>
      <%= if @show_self_model do %>
        <.chip>
          <span class="font-semibold">SelfModel</span>
          <span class="opacity-70">conf</span> {fmt(@sm_conf)} ·
          <span class="opacity-70">unc</span> {fmt(@sm_uncertainty)} ·
          <span class="opacity-70">stab</span> {fmt(@sm_stability)} ·
          <span class="opacity-70">vig</span> {fmt(@sm_vigilance)} ·
          <span class="opacity-70">load</span> {fmt(@sm_cognitive_load)} ·
          <span class="opacity-70">goals</span> {to_string(@sm_goal_count)}
          <%= if @sm_appraisal_target do %>
            · <span class="opacity-70">target</span> {to_string(@sm_appraisal_target)}
          <% end %>
          <%= if @sm_lifg_choices_count do %>
            · <span class="opacity-70">lifg</span> {to_string(@sm_lifg_choices_count)}
          <% end %>
          <%= if @sm_continuity_restored or @sm_continuity_degraded or @sm_continuity_reason do %>
            · <span class="opacity-70">continuity</span>
            <%= cond do %>
              <% @sm_continuity_restored -> %>
                restored
              <% @sm_continuity_degraded -> %>
                degraded
              <% true -> %>
                observed
            <% end %>
            <%= if @sm_continuity_reason do %>
              <span class="opacity-70">reason</span> {to_string(@sm_continuity_reason)}
            <% end %>
            <%= if @sm_continuity_snapshot_v do %>
              <span class="opacity-70">v</span> {to_string(@sm_continuity_snapshot_v)}
            <% end %>
          <% end %>
        </.chip>
      <% end %>
      <.chip>
        <button class="text-xs border px-2 py-1 rounded" phx-click="refresh">Refresh</button>
        <span class="opacity-60">Auto:</span> {(@auto_on && "ON") || "OFF"}
      </.chip>
    </div>
    """
  end

  # HUD chip component (internal)
  slot :inner_block, required: true

  defp chip(assigns) do
    ~H"""
    <span class="text-xs px-2 py-1 rounded-md border bg-white/70 text-zinc-700 flex items-center gap-1">
      {render_slot(@inner_block)}
    </span>
    """
  end

  # --- Blackboard panel ------------------------------------------------------

  attr :events, :list, default: []
  attr :filter, :string, default: ""
  attr :limit, :integer, default: 50

  def blackboard_panel(assigns) do
    now = System.system_time(:millisecond)
    q = (assigns[:filter] || "") |> String.trim() |> String.downcase()

    normalized =
      (assigns[:events] || [])
      |> Enum.map(&normalize_bb_event/1)

    filtered =
      if q == "" do
        normalized
      else
        Enum.filter(normalized, fn ev ->
          to_string(ev.tag) |> String.downcase() |> String.contains?(q) or
            ev.preview |> String.downcase() |> String.contains?(q)
        end)
      end

    view = filtered |> Enum.take(assigns[:limit] || 50)
    decorated = decorate_bb_view(view)
    copy_target_id = "blackboard-copy-target"
    copy_button_id = "blackboard-copy-btn"
    copy_dump = blackboard_copy_dump(filtered)
    # The full Brain report must include every retained event even while the
    # on-screen feed has an active filter. No second dump when unfiltered.
    full_copy_dump = if q == "", do: nil, else: blackboard_copy_dump(normalized)

    assigns =
      assigns
      |> assign(:now, now)
      |> assign(:q, assigns[:filter] || "")
      |> assign(:count, length(normalized))
      |> assign(:fcount, length(filtered))
      |> assign(:view, view)
      |> assign(:decorated, decorated)
      |> assign(:copy_target_id, copy_target_id)
      |> assign(:copy_button_id, copy_button_id)
      |> assign(:copy_dump, copy_dump)
      |> assign(:full_copy_dump, full_copy_dump)

    ~H"""
    <div class="rounded-xl border border-gray-200 dark:border-gray-700 p-4 bg-white/75 dark:bg-neutral-900/70">
      <div class="flex flex-col md:flex-row md:items-center md:justify-between gap-3">
        <div>
          <div class="text-sm font-semibold text-gray-700 dark:text-gray-200">Blackboard Feed</div>
          <div class="text-xs text-gray-500 dark:text-gray-400">
            showing {@fcount} / {@count} (latest {@limit})
          </div>
        </div>

        <div class="flex items-center gap-2">
          <form phx-change="bb_filter" class="flex items-center gap-2">
            <input
              type="text"
              name="q"
              value={@q}
              phx-debounce="150"
              placeholder="filter (tag / text)…"
              class="w-56 rounded-md border border-gray-200 dark:border-gray-700 bg-white/80 dark:bg-neutral-900 px-2 py-1 text-sm"
            />
          </form>
          <button
            id={@copy_button_id}
            type="button"
            data-clipboard-target={"##{@copy_target_id}"}
            data-clipboard-title="Blackboard feed"
            class="inline-flex items-center gap-1.5 rounded-md border border-gray-200 dark:border-gray-700 px-2.5 py-1 text-xs hover:bg-white dark:hover:bg-neutral-900 disabled:opacity-60"
            aria-label="Copy blackboard feed"
            title="Copy blackboard feed"
          >
            <.icon name="hero-clipboard-document" class="w-3.5 h-3.5" />
            <span>Copy</span>
          </button>
          <button
            type="button"
            phx-click="bb_clear"
            class="rounded-md border border-gray-200 dark:border-gray-700 px-2.5 py-1 text-xs hover:bg-white dark:hover:bg-neutral-900"
          >
            Clear
          </button>
        </div>
      </div>

      <pre id={@copy_target_id} class="sr-only"><%= @copy_dump %></pre>
      <%= if @full_copy_dump do %>
        <pre id="blackboard-full-copy-target" class="sr-only"><%= @full_copy_dump %></pre>
      <% end %>

      <div class="mt-3 space-y-2">
        <%= if @view == [] do %>
          <div class="text-sm text-gray-500 dark:text-gray-400">— no events —</div>
        <% else %>
          <%= for item <- @decorated do %>
            <%= case item do %>
              <% {:sep, sep} -> %>
                <div class="my-2 flex items-center gap-2">
                  <div class="h-px flex-1 bg-gray-200 dark:bg-gray-700"></div>
                  <div class="text-[10px] uppercase tracking-wide text-gray-500 dark:text-gray-400">
                    {sep.label}
                  </div>
                  <div class="h-px flex-1 bg-gray-200 dark:bg-gray-700"></div>
                </div>
              <% {:ev, ev} -> %>
                <details
                  open
                  class="rounded-lg border border-gray-200 dark:border-gray-700 bg-white/60 dark:bg-neutral-950/20 p-2"
                >
                  <summary class="cursor-pointer text-sm">
                    <span class="font-mono text-xs px-2 py-0.5 rounded bg-black/5 dark:bg-white/5 mr-2">
                      {to_string(ev.tag)}
                    </span>

                    <%= if is_integer(ev.frame_seq) do %>
                      <span class="font-mono text-[10px] px-1.5 py-0.5 rounded bg-black/5 dark:bg-white/5 mr-2">
                        F{to_string(ev.frame_seq)}
                      </span>
                    <% end %>

                    <span class="opacity-70 mr-2">
                      {format_age(@now, ev.at_ms)}
                    </span>

                    <span class="text-gray-700 dark:text-gray-200">
                      {ev.preview}
                    </span>
                  </summary>

                  <pre class="mt-2 text-xs leading-5 overflow-x-auto p-2 rounded bg-black/5 dark:bg-white/5"><%= inspect(ev.env, pretty: true, width: 100, limit: :infinity) %></pre>
                </details>
            <% end %>
          <% end %>
        <% end %>
      </div>
    </div>
    """
  end

  defp normalize_bb_event(%{at_ms: at, tag: tag, env: env} = m) do
    env_map = if(is_map(env), do: env, else: %{})

    frame_seq = mget(env_map, :frame_seq)
    frame_ts_ms = ms_from_env(env_map)

    at_ms =
      cond do
        is_integer(at) and at > 0 -> at
        frame_ts_ms > 0 -> frame_ts_ms
        true -> 0
      end

    %{
      id: Map.get(m, :id),
      at_ms: at_ms,
      frame_seq: if(is_integer(frame_seq), do: frame_seq, else: nil),
      frame_ts_ms: frame_ts_ms,
      tag: tag || :event,
      env: env,
      preview: preview_env(env)
    }
  end

  defp normalize_bb_event(env) do
    env_map = if(is_map(env), do: env, else: %{})
    frame_seq = mget(env_map, :frame_seq)
    frame_ts_ms = ms_from_env(env_map)

    %{
      id: nil,
      at_ms: if(frame_ts_ms > 0, do: frame_ts_ms, else: 0),
      frame_seq: if(is_integer(frame_seq), do: frame_seq, else: nil),
      frame_ts_ms: frame_ts_ms,
      tag: :event,
      env: env,
      preview: preview_env(env)
    }
  end

  defp ms_from_env(%{} = env) do
    v =
      mget(env, :at_ms) ||
        mget(env, :ts_ms) ||
        mget(env, :frame_ts_ms)

    to_ms(v)
  end

  defp ms_from_env(_), do: 0

  defp to_ms(v) when is_integer(v), do: v

  defp to_ms(v) when is_binary(v) do
    case Integer.parse(v) do
      {i, _} -> i
      _ -> 0
    end
  end

  defp to_ms(_), do: 0

  defp decorate_bb_view(events) when is_list(events) do
    {items, _prev} =
      Enum.reduce(events, {[], nil}, fn ev, {acc, prev} ->
        acc2 =
          case separator_for(prev, ev) do
            nil -> acc
            sep -> [{:sep, sep} | acc]
          end

        {[{:ev, ev} | acc2], ev}
      end)

    Enum.reverse(items)
  end

  defp decorate_bb_view(_), do: []

  defp separator_for(nil, ev) do
    %{label: separator_label(:start, ev)}
  end

  defp separator_for(prev, ev) when is_map(prev) and is_map(ev) do
    prev_seq = prev[:frame_seq]
    ev_seq = ev[:frame_seq]

    cond do
      is_integer(prev_seq) and is_integer(ev_seq) and prev_seq != ev_seq ->
        %{label: separator_label(:frame, ev)}

      is_integer(prev[:at_ms]) and is_integer(ev[:at_ms]) and
          abs(prev[:at_ms] - ev[:at_ms]) > 1_500 ->
        %{label: separator_label(:timegap, ev)}

      true ->
        nil
    end
  end

  defp separator_for(_prev, _ev), do: nil

  defp separator_label(kind, ev) do
    seq = ev[:frame_seq]
    ts = ev[:frame_ts_ms]
    ts_s = if(is_integer(ts) and ts > 0, do: format_ts(ts), else: "—")

    base =
      cond do
        is_integer(seq) -> "Frame #{seq}"
        true -> "Frame"
      end

    case kind do
      :start -> "#{base} · #{ts_s}"
      :frame -> "#{base} · #{ts_s}"
      :timegap -> "— #{base} · #{ts_s} —"
      _ -> "#{base} · #{ts_s}"
    end
  end

  defp format_ts(ms) when is_integer(ms) and ms > 0 do
    try do
      ms
      |> DateTime.from_unix!(:millisecond)
      |> Calendar.strftime("%H:%M:%S")
    rescue
      _ -> "#{ms}ms"
    end
  end

  defp format_ts(_), do: "—"

  defp preview_env(%{} = env) do
    case {mget(env, :kind), mget(env, :event)} do
      {:ml_turn, _} ->
        preview_ml_turn(env)

      {:telemetry, [:brain, :self_portrait, :monitor]} ->
        meta = mget(env, :meta) || %{}
        issue = mget(meta, :issue) || :unknown
        severity = mget(meta, :severity) || :info

        "self_portrait monitor: #{issue} #{severity}"

      _ ->
        inspect_preview(env)
    end
  end

  defp preview_env(env), do: inspect_preview(env)

  defp preview_ml_turn(%{} = env) do
    turn = mget(env, :turn) || %{}
    response = mget(turn, :response) || %{}

    case mget(response, :assistant_text) do
      text when is_binary(text) and text != "" ->
        profile = mget(response, :response_profile) || "response"
        mode = mget(response, :mode) || "mode?"

        "ml_turn response: #{profile} #{mode} #{preview_text(text)}"

      _ ->
        "ml_turn #{mget(env, :hint) || "turn record"}"
    end
  end

  defp preview_text(text) when is_binary(text) do
    if byte_size(text) > 80, do: binary_part(text, 0, 80) <> "…", else: text
  end

  defp inspect_preview(env) do
    s = inspect(env, pretty: false, limit: 50, printable_limit: 300)
    if byte_size(s) > 120, do: binary_part(s, 0, 120) <> "…", else: s
  end

  defp blackboard_copy_dump(events) when is_list(events) do
    events
    |> Enum.with_index(1)
    |> Enum.map_join("\n\n", fn {ev, idx} ->
      [
        "##{idx} tag=#{to_string(ev.tag)}",
        copy_frame_line(ev),
        "preview=#{ev.preview}",
        inspect(ev.env, pretty: true, width: 100, limit: :infinity)
      ]
      |> Enum.reject(&(&1 == ""))
      |> Enum.join("\n")
    end)
  end

  defp blackboard_copy_dump(_), do: ""

  defp copy_frame_line(ev) when is_map(ev) do
    seq = ev[:frame_seq]
    ts = ev[:frame_ts_ms] || ev[:at_ms]

    cond do
      is_integer(seq) and is_integer(ts) and ts > 0 -> "frame=#{seq} at=#{format_ts(ts)}"
      is_integer(seq) -> "frame=#{seq}"
      is_integer(ts) and ts > 0 -> "at=#{format_ts(ts)}"
      true -> ""
    end
  end

  defp format_age(now_ms, at_ms) when is_integer(at_ms) and at_ms > 0 do
    delta = max(now_ms - at_ms, 0)
    "#{delta}ms ago"
  end

  defp format_age(_now_ms, _at_ms), do: "—"

  # --- Working memory panel --------------------------------------------------

  # --- Working memory panel --------------------------------------------------

  # --- Working memory panel --------------------------------------------------

  attr :wm, :any, default: %{}

  def wm_panel(assigns) do
    wm = assigns[:wm] || %{}

    items =
      cond do
        is_map(wm) and is_list(wm[:items]) -> wm[:items]
        is_map(wm) and is_list(wm[:wm]) -> wm[:wm]
        is_map(wm) and is_list(wm[:value]) -> wm[:value]
        true -> []
      end

    empty? = items == []

    focus_item =
      Enum.find(items, fn item ->
        payload = mget(item, :payload)
        mget(payload, :kind) == :comprehension_frame and
          is_map(mget(payload, :context))
      end)

    focus_context = mget(mget(focus_item, :payload), :context) || %{}
    attention = mget(focus_context, :attention) || %{}
    goals = mget(attention, :goal_terms) || []

    assigns =
      assigns
      |> assign(:wm, wm)
      |> assign(:items, items)
      |> assign(:empty?, empty?)
      |> assign(:attention_topic, mget(focus_context, :topic))
      |> assign(:attention_subtopic, mget(focus_context, :subtopic))
      |> assign(:attention_current_events, mget(focus_context, :current_events?) == true)
      |> assign(:attention_goal_active, is_list(goals) and goals != [])
      |> assign(:attention_transition, mget(attention, :transition))
      |> assign(:attention_salience, mget(attention, :salience))
      |> assign(:attention_goals, if(is_list(goals), do: goals, else: []))
      |> assign(:attention_scope, mget(attention, :scope))
      |> assign(:attention_year, mget(mget(focus_context, :temporal_reference), :year))
      |> assign(:attention_verification, mget(focus_context, :verification))
      |> assign(:copy_target_id, "wm-copy-target")
      |> assign(:copy_button_id, "wm-copy-btn")

    ~H"""
    <section class="rounded-2xl border border-zinc-200 bg-white/70 p-4 shadow-sm dark:border-zinc-800 dark:bg-zinc-900/60">
      <div class="flex items-start justify-between gap-3">
        <div>
          <h3 class="text-sm font-semibold text-zinc-900 dark:text-zinc-100">
            Working Memory (WM)
          </h3>

          <p class="mt-1 text-xs text-zinc-500 dark:text-zinc-400">
            <%= if is_map(@wm) do %>
              <%= if @wm[:source] do %>
                source: {to_string(@wm[:source])}
              <% else %>
                —
              <% end %>
            <% else %>
              —
            <% end %>
          </p>
        </div>

        <%= unless @empty? do %>
          <button
            id={@copy_button_id}
            type="button"
            data-clipboard-target={"##{@copy_target_id}"}
            data-clipboard-title="Working memory"
            class="inline-flex items-center gap-2 rounded-lg border border-zinc-300 px-2.5 py-1.5 text-xs font-medium text-zinc-700 hover:bg-zinc-50 dark:border-zinc-700 dark:text-zinc-200 dark:hover:bg-zinc-800"
            aria-label="Copy working memory"
            title="Copy working memory"
          >
            Copy
          </button>
        <% end %>
      </div>

      <div
        id="attention-copy-target"
        class="mt-3 rounded-xl border border-zinc-200 bg-zinc-50 p-3 text-sm dark:border-zinc-700 dark:bg-zinc-800/60"
        data-attention-scope={@attention_scope || :none}
      >
        <div class="font-semibold text-zinc-800 dark:text-zinc-100">Conversational Attention</div>
        <%= if @attention_scope == :session do %>
          <dl class="mt-2 grid grid-cols-[auto_minmax(0,1fr)] gap-x-3 gap-y-1 text-xs text-zinc-700 dark:text-zinc-200">
            <dt class="text-zinc-500 dark:text-zinc-400">Active subject</dt>
            <dd class="min-w-0 break-words">{@attention_topic || if(@attention_goals == [], do: "No active subject", else: "Entity-focused context")}</dd>
            <dt :if={@attention_subtopic} class="text-zinc-500 dark:text-zinc-400">Subtopic</dt>
            <dd :if={@attention_subtopic} class="min-w-0 break-words">{@attention_subtopic}</dd>
            <dt class="text-zinc-500 dark:text-zinc-400">Focus transition</dt>
            <dd>{@attention_transition || :none}</dd>
            <dt class="text-zinc-500 dark:text-zinc-400">Goal state</dt>
            <dd>{if(@attention_goal_active, do: "Established · attention active", else: "No attention goal · context frame only")}</dd>
            <dt :if={@attention_current_events} class="text-zinc-500 dark:text-zinc-400">Recency</dt>
            <dd :if={@attention_current_events}>Dated news required for factual updates</dd>
            <dt class="text-zinc-500 dark:text-zinc-400">Salience</dt>
            <dd>{fmt(@attention_salience)}</dd>
            <dt class="text-zinc-500 dark:text-zinc-400">Goal terms</dt>
            <dd class="min-w-0 break-words">{Enum.join(@attention_goals, ", ")}</dd>
            <dt :if={@attention_year} class="text-zinc-500 dark:text-zinc-400">Year</dt>
            <dd :if={@attention_year}>{@attention_year}</dd>
            <dt class="text-zinc-500 dark:text-zinc-400">Gate</dt>
            <dd>Admitted via Basal Ganglia (frame present)</dd>
            <dt class="text-zinc-500 dark:text-zinc-400">Evidence</dt>
            <dd>{@attention_verification || :unknown} (not verified facts)</dd>
          </dl>
        <% else %>
          <p class="mt-2 text-xs text-zinc-500 dark:text-zinc-400">
            No session-scoped conversational attention frame in the latest WM snapshot.
            No WM gate or attention goal is established.
          </p>
        <% end %>
      </div>

      <%= if @empty? do %>
        <div class="mt-3 rounded-xl border border-dashed border-zinc-300 px-3 py-4 text-sm text-zinc-500 dark:border-zinc-700 dark:text-zinc-400">
          <%= if is_map(@wm) and is_integer(@wm[:capacity]) do %>
             0 / {@wm[:capacity]} slots active
           <% else %>
             — working-memory snapshot unavailable —
           <% end %>
        </div>
      <% else %>
        <pre
          id={@copy_target_id}
          class="mt-3 overflow-x-auto rounded-xl bg-zinc-950 p-3 text-xs leading-5 text-zinc-100"
        ><%= inspect(@wm, pretty: true, width: 100, limit: :infinity) %></pre>
      <% end %>
    </section>
    """
  end

  # --- Live state ------------------------------------------------------------

  attr :state, :any, default: %{}

  def live_state_panel(assigns) do
    st = assigns[:state] || %{}

    assigns =
      assigns
      |> assign(:proc, Map.get(st, :process) || Map.get(st, :process_name) ||
         Map.get(st, :registered_name) || "N/A")
      |> assign(:pid, Map.get(st, :pid) || "N/A")
      |> assign(:q, Map.get(st, :queue, 0))
      |> assign(:cur, Map.get(st, :current) || Map.get(st, :current_msg))
      |> assign(:state_dump, Map.get(st, :state, st))

    ~H"""
    <div class="border rounded-xl p-4 shadow-sm">
      <h2 class="font-semibold mb-2">Live state</h2>

      <div class="text-sm space-y-1 mb-2">
        <div><span class="opacity-60">process:</span> <code>{inspect(@proc)}</code></div>
        <div><span class="opacity-60">pid:</span> <code>{inspect(@pid)}</code></div>
        <div><span class="opacity-60">queue:</span> {@q}</div>
        <div><span class="opacity-60">current:</span> {inspect(@cur || :idle)}</div>
      </div>

      <div class="text-sm text-zinc-500">State</div>
      <pre class="text-xs bg-zinc-50 p-2 rounded border mt-1 overflow-x-auto">
        <%= inspect(@state_dump, limit: :infinity) %>
      </pre>
    </div>
    """
  end

  # --- Module status ---------------------------------------------------------

  attr :status, :any, required: true
  attr :selected, :atom, default: :lifg

  def module_status_panel(assigns) do
    stat = assigns[:status] || %{}

    {tag_level, tag_text} =
      cond do
        stat[:status] in [:up, :running, :ok, :ready] or Map.get(stat, :ok?, false) ->
          {:ok, "running"}

        stat[:status] == :available ->
          {:ok, "available"}

        stat[:status] == :down or stat[:error] in [:not_running, :noproc] ->
          {:warn, "not running"}

        true ->
          {:neutral, "unknown"}
      end

    assigns =
      assigns
      |> assign(:tag_level, tag_level)
      |> assign(:tag_text, tag_text)
      |> assign(:status, stat)

    ~H"""
    <div class="border rounded-xl p-4 shadow-sm">
      <div class="flex items-center justify-between mb-2">
        <h2 class="font-semibold">
          Module Status — {@selected |> to_string() |> String.upcase()}
        </h2>
        <span class={["text-xs px-2 py-1 rounded border", status_badge_class(@tag_level)]}>
          {@tag_text}
        </span>
      </div>

      <%= if @status == %{} do %>
        <div class="text-sm text-zinc-400">No status available</div>
      <% else %>
        <%= if @status[:status] in [:up, :running, :ok, :ready, :available] do %>
          <div class="text-sm text-zinc-500 mb-1">Details</div>
          <pre class="text-xs bg-zinc-50 p-2 rounded border overflow-x-auto">
            <%= inspect(@status, limit: :infinity) %>
          </pre>
        <% else %>
          <div class="text-sm">
            {case @status[:error] do
              :not_running -> "Region process is not running."
              :noproc -> "No process registered for this region."
              {:exit, r} -> "Exited while fetching status: #{inspect(r)}"
              other -> "Status unavailable: #{inspect(other)}"
            end}
          </div>
        <% end %>
      <% end %>
    </div>
    """
  end

  defp status_badge_class(:ok), do: "border-green-400 text-green-600"
  defp status_badge_class(:warn), do: "border-amber-400 text-amber-600"
  defp status_badge_class(_neutral), do: "border-zinc-300 text-zinc-600"

  # --- Mood panel ------------------------------------------------------------

  def mood_panel(assigns) do
    mood = Map.get(assigns, :mood, %{levels: %{}, derived: %{}, tone: :neutral})

    assigns =
      assigns
      |> assign(:levels, Map.get(mood, :levels, %{}) || %{})
      |> assign(:derived, Map.get(mood, :derived, %{}) || %{})
      |> assign(:tone, Map.get(mood, :tone, :neutral) || :neutral)
      |> assign(:pressure_label, Map.get(mood, :pressure_label, :baseline) || :baseline)
      |> assign(:mood_trace, mood |> Map.get(:mood_trace, []) |> List.wrap() |> Enum.take(5))

    ~H"""
    <div class="border rounded-xl p-4 shadow-sm">
      <div class="flex items-center justify-between mb-3">
        <h2 class="font-semibold">Mood</h2>
        <div class="flex items-center gap-2">
          <span class="text-xs text-zinc-500">{to_string(@pressure_label)}</span>
          <span class={["text-xs px-2 py-1 rounded border", tone_class(@tone)]}>
            {to_string(@tone)}
          </span>
        </div>
      </div>

      <div class="grid grid-cols-2 gap-4">
        <div>
          <h3 class="text-sm text-zinc-500 mb-1">Neuromodulators</h3>
          <.kv label="DA" value={fmt(@levels[:da])} />
          <.kv label="5HT" value={fmt(@levels[:"5ht"])} />
          <.kv label="GLU" value={fmt(@levels[:glu])} />
          <.kv label="NE" value={fmt(@levels[:ne])} />
        </div>

        <div>
          <h3 class="text-sm text-zinc-500 mb-1">Derived</h3>
          <.kv label="Exploration" value={fmt(@derived[:exploration])} />
          <.kv label="Inhibition" value={fmt(@derived[:inhibition])} />
          <.kv label="Vigilance" value={fmt(@derived[:vigilance])} />
          <.kv label="Plasticity" value={fmt(@derived[:plasticity])} />
        </div>
      </div>

      <div :if={@mood_trace != []} class="mt-4 border-t pt-3">
        <h3 class="text-sm text-zinc-500 mb-1">Recent pressure</h3>
        <div class="space-y-1">
          <div :for={entry <- @mood_trace} class="text-xs font-mono text-zinc-600">
            {format_mood_trace(entry)}
          </div>
        </div>
      </div>
    </div>
    """
  end

  # --- small UI helpers ------------------------------------------------------

  attr :label, :any, required: true
  attr :value, :any, required: true

  defp kv(assigns) do
    ~H"""
    <div class="flex items-center justify-between py-0.5">
      <span class="text-sm text-zinc-500">{@label}</span>
      <span class="font-mono text-sm">{@value}</span>
    </div>
    """
  end

  defp tone_class(:positive), do: "border-green-400 text-green-600"
  defp tone_class(:negative), do: "border-red-400 text-red-600"
  defp tone_class(:cautious), do: "border-amber-400 text-amber-700"
  defp tone_class(_), do: "border-zinc-300 text-zinc-600"

  defp fmt(nil), do: "—"

  defp fmt(v) when is_integer(v),
    do: :io_lib.format("~.3f", [v * 1.0]) |> IO.iodata_to_binary()

  defp fmt(v) when is_float(v),
    do: :io_lib.format("~.3f", [v]) |> IO.iodata_to_binary()

  defp fmt(v), do: to_string(v)

  defp format_mood_trace(%{} = entry) do
    source = Map.get(entry, :source) || Map.get(entry, "source")
    pressure = Map.get(entry, :pressure_label) || Map.get(entry, "pressure_label")
    deltas = Map.get(entry, :deltas) || Map.get(entry, "deltas") || %{}

    delta_text =
      [:ne, :"5ht", :da, :glu]
      |> Enum.map(fn key ->
        value = Map.get(deltas, key, Map.get(deltas, Atom.to_string(key)))
        if is_number(value), do: "#{key}=#{format_signed(value)}", else: nil
      end)
      |> Enum.reject(&is_nil/1)
      |> Enum.join(" ")

    [inspect(source), pressure && "-> #{pressure}", delta_text]
    |> Enum.reject(&(&1 in [nil, ""]))
    |> Enum.join(" ")
  end

  defp format_mood_trace(_), do: ""

  defp format_signed(value) when is_number(value) do
    rounded = Float.round(value * 1.0, 2)
    sign = if rounded >= 0, do: "+", else: ""
    sign <> :erlang.float_to_binary(rounded, decimals: 2)
  end

  defp format_signed(_), do: "n/a"

  defp fmt_pct(nil), do: "--"
  defp fmt_pct(v) when is_integer(v), do: "#{v}%"

  # Treat floats in 0..1 as probability; otherwise treat as 0..100 already
  defp fmt_pct(v) when is_float(v) and v >= 0.0 and v <= 1.0,
    do: :io_lib.format("~.1f%", [v * 100.0]) |> IO.iodata_to_binary()

  defp fmt_pct(v) when is_float(v),
    do: :io_lib.format("~.1f%", [v]) |> IO.iodata_to_binary()

  defp fmt_pct(v), do: to_string(v)

  # --- tiny helpers for mixed-key maps + mood dims --------------------------

  defp mget(m, k) when is_map(m),
    do: Map.get(m, k) || Map.get(m, to_string(k))

  defp mget(_, _), do: nil

  defp mget_in(m, [k | rest]) when is_map(m) do
    case mget(m, k) do
      %{} = next -> mget_in(next, rest)
      other -> other
    end
  end

  defp mget_in(_, _), do: nil

  defp nonempty_map(%{} = m) when map_size(m) > 0, do: m
  defp nonempty_map(_), do: nil

  # Try nested `mood.derived[key]`, then flat `mood[key]`
  defp mood_val(%{} = mood, key) do
    derived = mget(mood, :derived) || %{}
    mget(derived, key) || mget(mood, key)
  end

  defp mood_val(_, _), do: nil

  defp truthy?(v) when v in [true, "true", "TRUE", "1", 1, true, :yes, "yes", "on", "ON"],
    do: true

  defp truthy?(_), do: false

  defp self_hit?(snap) do
    truthy?(mget_in(snap, [:attention, :self_name, :hit?])) or
      truthy?(mget_in(snap, [:attention, :self_name, :hit])) or
      truthy?(mget_in(snap, [:attention_stamp, :self_name_hit?])) or
      truthy?(mget_in(snap, [:attention, :self_hit]))
  end

  defp normalize_wm(nil), do: nil
  defp normalize_wm(%{} = wm), do: wm

  defp normalize_wm(other) when is_list(other) do
    # if someone passes a list of items, treat length as size
    %{size: length(other)}
  end

  defp normalize_wm(_), do: nil
end
