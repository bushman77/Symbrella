defmodule SymbrellaWeb.Components.Brain.ExperimentPanel do
  use Phoenix.Component
  alias Brain.Experiment.{Protocol, Report}

  attr :run, :map, required: true
  attr :error, :any, default: nil

  def panel(assigns) do
    ~H"""
    <section id="sensory-laboratory" phx-hook="SensoryExperiment"
      data-cue={cue(@run)}
      class="mx-4 my-5 rounded-xl border border-cyan-400/30 bg-zinc-950 p-5 text-zinc-100 sm:mx-6">
      <h2 class="text-xl font-semibold text-cyan-200">Sensory laboratory</h2>
      <p class="mt-1 text-sm text-zinc-400">
        Guided visual experiments. Server timing and collection continue without this tab.
        Instructions are human-operated; audio cues require an active browser and may be missed.
      </p>
      <p :if={@error} role="alert" class="mt-3 text-amber-300">{inspect(@error)}</p>
      <%= if @run.stage in [:idle, :unavailable, :completed, :aborted] do %>
        <.form for={%{}} as={:experiment} id="experiment-start-form" phx-submit="experiment-start"
          class="mt-4 flex flex-wrap items-end gap-3">
          <label class="grid gap-1 text-sm">
            Protocol
            <select name="experiment[protocol]" class="rounded border border-zinc-600 bg-zinc-900 p-2">
              <option :for={p <- Protocol.all()} value={p.id}>{p.name}</option>
            </select>
          </label>
          <button id="experiment-start" type="submit" disabled={@run.stage == :unavailable}
            class="rounded bg-cyan-700 px-4 py-2 font-semibold disabled:opacity-40">Start experiment</button>
        </.form>
      <% end %>
      <%= if @run.stage in [:preparing, :measuring, :paused, :completed, :aborted] do %>
        <div class="mt-5 grid gap-4 lg:grid-cols-2">
          <div class="rounded-xl border border-cyan-400/20 bg-zinc-900 p-5" aria-live="polite">
            <p class="text-sm uppercase tracking-wider text-cyan-300">
              {stage_label(@run.stage)} · Phase {@run.index + 1} / {length(@run.protocol.phases)}
            </p>
            <h3 id="experiment-phase" class="mt-2 text-2xl font-semibold">{@run.phase.name}</h3>
            <p id="experiment-instruction" class="mt-3 text-lg">{@run.phase.instruction}</p>
            <p :if={@run.stage == :preparing} class="mt-2 text-amber-200">Prepare now. Measurements begin at the next cue.</p>
            <p :if={@run.stage == :measuring} class="mt-2 text-emerald-200">Hold this condition until the next cue.</p>
            <p :if={@run.stage == :paused} class="mt-2 text-amber-200">Paused. No new paused-interval samples will be included.</p>
            <p :if={@run.stage in [:completed, :aborted]} class="mt-2 text-zinc-300">Run ended. You may return the camera to its normal condition.</p>
            <div id="experiment-countdown" class="mt-4 text-5xl font-bold tabular-nums">{seconds(@run.remaining_ms)}s</div>
            <div class="mt-4 flex flex-wrap gap-2">
              <button :if={@run.stage in [:preparing, :measuring]} id="experiment-pause" type="button"
                phx-click="experiment-pause" class="rounded border border-zinc-500 px-4 py-2">Pause</button>
              <button :if={@run.stage == :paused} id="experiment-resume" type="button"
                phx-click="experiment-resume" class="rounded bg-cyan-700 px-4 py-2">Resume</button>
              <button :if={@run.stage in [:preparing, :measuring, :paused]} id="experiment-abort" type="button"
                phx-click="experiment-abort" class="rounded border border-rose-400/60 px-4 py-2">Abort</button>
            </div>
          </div>
          <ol class="space-y-2">
            <li :for={{p, index} <- Enum.with_index(@run.protocol.phases)}
              class={["rounded border p-3", if(index == @run.index, do: "border-cyan-400/60", else: "border-zinc-700")]}>
              <span class="font-medium">{index + 1}. {p.name}</span>
              <span class="ml-2 text-xs text-zinc-400">{phase_status(@run, index)} · {seconds(p.duration_ms)}s</span>
            </li>
          </ol>
        </div>
        <div class="mt-5">
          <h3 class="font-semibold text-cyan-200">Measurements by phase</h3>
          <p class="text-xs text-zinc-400">
            {length(@run.samples)} retained samples · {@run.overflow} over capacity.
            Preparation and pause intervals excluded; delayed completions may update closed phases.
            Method-specific summaries, not recognition or cognitive activity.
          </p>
          <div :for={summary <- @run.summaries} class="mt-3 rounded border border-zinc-700 p-3">
            <h4 class="font-medium">{summary.name} · {summary.count} samples</h4>
            <p :if={summary.count == 0} class="text-xs text-zinc-400">No measured samples yet.</p>
            <div :for={group <- summary.methods} class="mt-2 overflow-x-auto">
              <p class="text-xs text-zinc-400">{group.method} · {group.count} samples</p>
              <table class="w-full text-left text-sm">
                <thead><tr><th>Metric</th><th>n</th><th>Mean</th><th>Min</th><th>Max</th><th>SD</th></tr></thead>
                <tbody>
                  <tr :for={metric <- Report.metrics()} class="border-t border-zinc-800">
                    <td>{metric}</td><td>{group.metrics[metric].count}</td>
                    <td>{fmt(group.metrics[metric].mean)}</td><td>{fmt(group.metrics[metric].min)}</td>
                    <td>{fmt(group.metrics[metric].max)}</td><td>{fmt(group.metrics[metric].stddev)}</td>
                  </tr>
                </tbody>
              </table>
            </div>
          </div>
          <button id="experiment-download" type="button" data-experiment-download
            class="mt-3 rounded border border-cyan-400/40 px-4 py-2">Download experiment report (.json)</button>
          <pre id="experiment-export-data" hidden>{Jason.encode!(export(@run))}</pre>
        </div>
      <% end %>
    </section>
    """
  end

  defp seconds(ms), do: div(ms + 999, 1000)
  defp fmt(nil), do: "—"
  defp fmt(x), do: :erlang.float_to_binary(x * 1.0, decimals: 4)

  defp cue(%{id: id, index: index, stage: stage}), do: "#{id}:#{index}:#{stage}"
  defp cue(_), do: "idle"
  defp stage_label(:preparing), do: "Prepare"
  defp stage_label(:measuring), do: "Measuring"
  defp stage_label(:paused), do: "Paused"
  defp stage_label(:completed), do: "Completed"
  defp stage_label(:aborted), do: "Aborted"

  defp phase_status(run, index) do
    cond do
      index < run.index -> "Completed"
      index > run.index -> "Pending"
      true -> stage_label(run.stage)
    end
  end

  defp export(run), do: Map.take(run, [:id, :protocol, :stage, :started_at_ms,
    :ended_at_ms, :windows, :samples, :summaries, :overflow, :pauses])
end
