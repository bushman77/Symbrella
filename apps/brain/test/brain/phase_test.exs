defmodule Brain.PhaseTest do
  use ExUnit.Case, async: false

  alias Brain.Phase

  setup do
    previous = Application.get_env(:brain, Phase)

    on_exit(fn ->
      case previous do
        nil -> Application.delete_env(:brain, Phase)
        value -> Application.put_env(:brain, Phase, value)
      end
    end)

    Application.delete_env(:brain, Phase)
    :ok
  end

  defp configure(opts), do: Application.put_env(:brain, Phase, opts)

  describe "the P-072 regression" do
    test "current/0 returns a named phase, never the clock fraction" do
      assert Phase.current() in Phase.phases()
      refute is_float(Phase.current())
    end

    test "gates no longer return false unconditionally" do
      # Before P-072 every one of these was false forever, because a float was
      # compared against an atom.
      assert Phase.allow?(:external)
    end

    test "fraction/0 still exposes the raw clock position" do
      value = Phase.fraction()
      assert is_float(value)
      assert value >= 0.0 and value < 1.0
    end
  end

  describe "default source" do
    test "defaults to :always_external" do
      assert Phase.source() == :always_external
      assert Phase.current() == :external
    end

    test "external work is never deferred" do
      assert Phase.allow?(:external)
    end

    test "internal work is not scheduled by default" do
      refute Phase.allow?(:internal)
      refute Phase.allow?(:integrate)
    end

    test "an unrecognized source falls back to the default" do
      configure(source: :nonsense)
      assert Phase.source() == :always_external
      assert Phase.current() == :external
    end

    test "a non-keyword config does not raise" do
      configure(:garbage)
      assert Phase.source() == :always_external
      assert Phase.current() == :external
    end

    test "the clock fraction is ignored when the source is not :clock" do
      configure(source: :always_external, bands: [external: 0.0, internal: 0.1])
      assert Phase.phase_for(0.95) == :internal
      assert Phase.current() == :external
    end
  end

  describe "clock-banded source" do
    setup do
      configure(source: :clock, bands: [external: 0.0, integrate: 0.5, internal: 0.7])
      :ok
    end

    test "maps a fraction to the band it falls in" do
      assert Phase.phase_for(0.0) == :external
      assert Phase.phase_for(0.49) == :external
      assert Phase.phase_for(0.5) == :integrate
      assert Phase.phase_for(0.69) == :integrate
      assert Phase.phase_for(0.7) == :internal
      assert Phase.phase_for(0.99) == :internal
    end

    test "a lower bound is inclusive" do
      assert Phase.phase_for(0.5) == :integrate
      assert Phase.phase_for(0.7) == :internal
    end

    test "integers are accepted as fractions" do
      assert Phase.phase_for(0) == :external
    end

    test "roles follow the resolved phase" do
      configure(source: :clock, bands: [internal: 0.0])
      assert Phase.current() == :internal
      assert Phase.allow?(:internal)
      refute Phase.allow?(:external)
    end

    test "integrate satisfies the internal role but not the external one" do
      configure(source: :clock, bands: [integrate: 0.0])
      assert Phase.current() == :integrate
      assert Phase.allow?(:internal)
      refute Phase.allow?(:external)
      assert Phase.allow?(:integrate)
    end

    test "a fraction below every band falls back to the lowest band" do
      configure(source: :clock, bands: [integrate: 0.4, internal: 0.8])
      assert Phase.phase_for(0.1) == :integrate
    end

    test "a non-numeric fraction is treated as external" do
      assert Phase.phase_for(:nope) == :external
      assert Phase.phase_for(nil) == :external
    end
  end

  describe "band normalization" do
    test "bands are sorted ascending regardless of config order" do
      configure(source: :clock, bands: [internal: 0.7, external: 0.0, integrate: 0.5])

      assert [{:external, +0.0}, {:integrate, 0.5}, {:internal, 0.7}] = Phase.bands()
    end

    test "unknown phase names are dropped" do
      configure(source: :clock, bands: [external: 0.0, wishful: 0.5])
      assert [{:external, +0.0}] = Phase.bands()
    end

    test "out-of-range bounds are dropped" do
      configure(source: :clock, bands: [external: 0.0, integrate: 1.0, internal: -0.2])
      assert [{:external, +0.0}] = Phase.bands()
    end

    test "non-numeric bounds are dropped" do
      configure(source: :clock, bands: [external: 0.0, integrate: "half"])
      assert [{:external, +0.0}] = Phase.bands()
    end

    test "a duplicate phase keeps a single entry" do
      configure(source: :clock, bands: [external: 0.0, external: 0.6])
      assert [{:external, _}] = Phase.bands()
    end

    test "bands given as a map are accepted" do
      configure(source: :clock, bands: %{external: 0.0, internal: 0.6})
      assert [{:external, +0.0}, {:internal, 0.6}] = Phase.bands()
    end

    test "an unusable band list falls back to the defaults" do
      configure(source: :clock, bands: [nothing: :useful])

      assert [{:external, +0.0}, {:integrate, 0.5}, {:internal, 0.7}] = Phase.bands()
    end

    test "a malformed bands value falls back to the defaults" do
      configure(source: :clock, bands: :oops)

      assert [{:external, +0.0}, {:integrate, 0.5}, {:internal, 0.7}] = Phase.bands()
    end

    test "integer bounds are normalized to floats" do
      configure(source: :clock, bands: [external: 0, internal: 0.5])
      assert [{:external, bound}, {:internal, _}] = Phase.bands()
      assert is_float(bound)
    end
  end

  describe "allow?/1 contract" do
    test "an unknown atom is allowed only if it is the current phase" do
      refute Phase.allow?(:something_else)
    end

    test "a non-atom argument is allowed" do
      assert Phase.allow?("external")
      assert Phase.allow?(42)
    end
  end

  describe "summary/0" do
    test "reports source, fraction, phase, bands and both role gates" do
      summary = Phase.summary()

      assert summary.source == :always_external
      assert summary.phase == :external
      assert is_float(summary.fraction)
      assert is_list(summary.bands)
      assert summary.allows_external?
      refute summary.allows_internal?
    end

    test "tracks a banded configuration" do
      configure(source: :clock, bands: [internal: 0.0])
      summary = Phase.summary()

      assert summary.source == :clock
      assert summary.phase == :internal
      assert summary.allows_internal?
      refute summary.allows_external?
    end
  end
end
