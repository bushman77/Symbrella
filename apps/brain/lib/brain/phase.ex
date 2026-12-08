defmodule Brain.Phase do
  @moduledoc """
  Zero-coupling facade for **phase-aware gating** (P-072).

  Usage:
      if Brain.Phase.allow?(:external), do: do_disambiguation(), else: {:defer, :phase}
      if Brain.Phase.allow?(:internal), do: run_replay(),        else: :skip

  ## What was wrong before P-072

  `current/0` returned `Brain.CycleClock.phase/0`, which is
  `rem(seq, hz) / hz` — a float in `[0.0, 1.0)`. `allow?/1` then compared that
  float against atoms (`:external`, `:internal`, `:integrate`). A float never
  equals an atom, so **every gate returned `false` unconditionally**. Nothing in
  the umbrella called this module, so nothing was broken at runtime, but the
  usage in the docstring above would have silently disabled disambiguation
  forever. The clock's `phase/0` almost certainly used to return an atom and
  became a fraction, orphaning this facade.

  Also corrected: `current/0` was documented as starting the clock. It does not.
  `CycleClock.snapshot/0` returns a default snapshot when the clock is not
  running, and the root supervisor owns starting it.

  ## Named phases versus the clock fraction

  Two different things are now named separately:

    * `fraction/0` — the raw `[0.0, 1.0)` position in the clock's 1-second
      window, as the HUD and `Brain.CycleMetrics` already consume it.
    * `current/0` — one of `:external`, `:integrate`, `:internal`.

  How `current/0` is derived is configurable, because the two sensible readings
  have very different consequences:

      config :brain, Brain.Phase,
        source: :always_external,
        bands: [external: 0.0, integrate: 0.5, internal: 0.7]

    * `:always_external` (default) — always `:external`; nothing is ever
      deferred. This is the right default for a conversational runtime: gating
      disambiguation on a wall clock would add up to a full cycle of latency to
      a user turn for no benefit, since Symbrella's phase is not actually
      coupled to a sensorimotor loop yet.
    * `:clock` — split the clock window into bands. Opt-in, for replay and
      consolidation scheduling experiments where "do internal work in the gaps"
      is the point. The default band boundaries are a **placeholder**, not a
      claim about cognitive timing; set them deliberately before relying on them.

  Bands are given as `{phase, lower_bound}` and matched by the greatest bound
  less than or equal to `fraction/0`. Malformed config falls back to the
  defaults rather than raising, since this is a gating facade and a config typo
  should not take the runtime down.

  This module reads the clock and config only. It holds no state, starts no
  process, and gates nothing on its own.
  """

  @type phase :: :external | :integrate | :internal

  @phases [:external, :integrate, :internal]
  @external_phases [:external]
  @internal_phases [:internal, :integrate]

  @default_source :always_external
  @default_bands [external: 0.0, integrate: 0.5, internal: 0.7]

  @doc "The known named phases."
  @spec phases() :: [phase()]
  def phases, do: @phases

  @doc """
  Raw clock position: a float in `[0.0, 1.0)` within the clock's 1-second window.

  Safe when the clock is not running; `Brain.CycleClock` reports a default
  snapshot in that case.
  """
  @spec fraction() :: float()
  def fraction do
    case Brain.CycleClock.phase() do
      value when is_number(value) -> value * 1.0
      _ -> 0.0
    end
  end

  @doc """
  The current named phase.

  Does **not** start the clock; the root supervisor owns that.
  """
  @spec current() :: phase()
  def current do
    case source() do
      :clock -> phase_for(fraction())
      _ -> :external
    end
  end

  @doc """
  Allow predicate for roles or exact phases.

    * `:external` — allowed in `#{inspect(@external_phases)}`
    * `:internal` — allowed in `#{inspect(@internal_phases)}`
    * any other atom — allowed only if the current phase equals it
    * anything else — allowed

  `:external` and `:internal` are role names and are deliberately not treated as
  exact phase names, which is why `:external` is both.
  """
  @spec allow?(term()) :: boolean()
  def allow?(:external), do: current() in @external_phases
  def allow?(:internal), do: current() in @internal_phases
  def allow?(phase) when is_atom(phase), do: current() == phase
  def allow?(_), do: true

  @doc "Resolved `:source` setting: `:always_external` or `:clock`."
  @spec source() :: :always_external | :clock
  def source do
    case config(:source, @default_source) do
      :clock -> :clock
      :always_external -> :always_external
      _ -> @default_source
    end
  end

  @doc """
  Resolved band boundaries, as `{phase, lower_bound}` sorted ascending.

  Only known phases with numeric bounds in `[0.0, 1.0)` are kept. If nothing
  usable survives, the defaults are returned.
  """
  @spec bands() :: [{phase(), float()}]
  def bands do
    normalized =
      config(:bands, @default_bands)
      |> normalize_bands()

    case normalized do
      [] -> normalize_bands(@default_bands)
      valid -> valid
    end
  end

  @doc """
  The named phase a given clock fraction falls in, under the current bands.

  Exposed so a caller can reason about a fraction it already holds without
  re-reading the clock.
  """
  @spec phase_for(number()) :: phase()
  def phase_for(value) when is_number(value) do
    position = value * 1.0
    resolved = bands()

    matched =
      resolved
      |> Enum.filter(fn {_phase, lower} -> lower <= position end)
      |> List.last()

    case matched do
      {phase, _lower} -> phase
      nil -> resolved |> List.first() |> elem(0)
    end
  end

  def phase_for(_value), do: :external

  @doc "Compact, dashboard-safe summary of the current gating state."
  @spec summary() :: map()
  def summary do
    current = current()

    %{
      source: source(),
      fraction: fraction(),
      phase: current,
      bands: bands(),
      allows_external?: current in @external_phases,
      allows_internal?: current in @internal_phases
    }
  end

  # ── Internals ──────────────────────────────────────────────────────────────

  defp config(key, default) do
    :brain
    |> Application.get_env(__MODULE__, [])
    |> fetch(key, default)
  end

  defp fetch(cfg, key, default) when is_list(cfg), do: Keyword.get(cfg, key, default)
  defp fetch(cfg, key, default) when is_map(cfg), do: Map.get(cfg, key, default)
  defp fetch(_cfg, _key, default), do: default

  defp normalize_bands(bands) when is_list(bands) do
    bands
    |> Enum.flat_map(fn
      {phase, lower} when is_number(lower) -> band_entry(phase, lower)
      _ -> []
    end)
    |> Enum.uniq_by(fn {phase, _lower} -> phase end)
    |> Enum.sort_by(fn {_phase, lower} -> lower end)
  end

  defp normalize_bands(bands) when is_map(bands), do: normalize_bands(Map.to_list(bands))
  defp normalize_bands(_bands), do: []

  defp band_entry(phase, lower) when phase in @phases do
    bounded = lower * 1.0

    if bounded >= 0.0 and bounded < 1.0 do
      [{phase, bounded}]
    else
      []
    end
  end

  defp band_entry(_phase, _lower), do: []
end
