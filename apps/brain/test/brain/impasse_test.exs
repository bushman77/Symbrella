defmodule Brain.ImpasseTest do
  use ExUnit.Case, async: true

  alias Brain.{Impasse, Preferences}
  alias Brain.LIFG.CompetitionMetrics

  defp metrics(rows, opts \\ []), do: CompetitionMetrics.measure(rows, opts)

  describe "new/1 normalization" do
    test "assigns an id, timestamp and item count" do
      impasse = Impasse.new(%{type: :tie, items: [:a, :b]})

      assert is_binary(impasse.id)
      assert impasse.item_count == 2
      assert impasse.at_ms > 0
      refute impasse.quiescence
    end

    test "forces the Soar-legal choices value for each type" do
      assert %{choices: :multiple} = Impasse.new(%{type: :tie, choices: :none})
      assert %{choices: :multiple} = Impasse.new(%{type: :conflict, choices: :none})
      assert %{choices: :none} = Impasse.new(%{type: :no_change, choices: :multiple})

      assert %{choices: :constraint_failure} =
               Impasse.new(%{type: :constraint_failure, choices: :multiple})
    end

    test "an unknown type degrades to no_change rather than inventing a fifth" do
      assert %{type: :no_change, choices: :none} = Impasse.new(%{type: :something_else})
    end

    test "accepts hyphenated Soar spellings" do
      assert %{type: :constraint_failure} = Impasse.new(%{type: "constraint-failure"})
      assert %{type: :no_change} = Impasse.new(%{type: "no-change"})
      assert %{type: :tie} = Impasse.new(%{type: "tie"})
    end

    test "deduplicates items and wraps a bare item" do
      assert %{items: [:a, :b], item_count: 2} =
               Impasse.new(%{type: :tie, items: [:a, :b, :a]})

      assert %{items: [:a], item_count: 1} = Impasse.new(%{type: :no_change, items: :a})
    end

    test "a string reason does not leak into the atom table" do
      assert %{reason: :unspecified} = Impasse.new(%{type: :tie, reason: "made up"})
    end

    test "only :state survives as an attribute" do
      assert %{attribute: :state} = Impasse.new(%{type: :no_change, attribute: :state})
      assert %{attribute: :operator} = Impasse.new(%{type: :no_change, attribute: :nonsense})
    end
  end

  describe "from_preferences/2" do
    test "carries a preference tie through unchanged" do
      {:impasse, raw, _trace} =
        Preferences.resolve([Preferences.acceptable(:a), Preferences.acceptable(:b)])

      impasse = Impasse.from_preferences(raw)

      assert impasse.type == :tie
      assert impasse.source == :preferences
      assert impasse.reason == :no_separating_preference
      assert Enum.sort(impasse.items) == [:a, :b]
    end

    test "conflict is reachable only through symbolic preferences" do
      {:impasse, raw, _trace} =
        Preferences.resolve([
          Preferences.acceptable(:a),
          Preferences.acceptable(:b),
          Preferences.better(:a, :b),
          Preferences.better(:b, :a)
        ])

      assert %{type: :conflict, choices: :multiple} = Impasse.from_preferences(raw)
    end

    test "constraint failure is reachable only through symbolic preferences" do
      {:impasse, raw, _trace} =
        Preferences.resolve([
          Preferences.require_item(:a),
          Preferences.require_item(:b)
        ])

      assert %{type: :constraint_failure, choices: :constraint_failure} =
               Impasse.from_preferences(raw)
    end
  end

  describe "from_competition_metrics/2" do
    test "an exact tie becomes a tie impasse carrying the tied ids" do
      result = Impasse.from_competition_metrics(metrics([{"a", 0.5}, {"b", 0.5}]))

      assert {:ok, impasse} = result
      assert impasse.type == :tie
      assert impasse.source == :lifg_competition
      assert impasse.reason == :exact_tie
      assert Enum.sort(impasse.items) == ["a", "b"]
      assert impasse.detail.status == :tied
    end

    test "a clearly separated distribution is not an impasse" do
      assert :none = Impasse.from_competition_metrics(metrics([{"a", 0.99}, {"b", 0.01}]))
    end

    test "a thin relative margin impasses even without an exact tie" do
      assert {:ok, impasse} =
               Impasse.from_competition_metrics(metrics([{"a", 0.51}, {"b", 0.49}]))

      assert impasse.type == :tie
      assert impasse.reason in [:thin_margin, :high_entropy]
    end

    test "thresholds are configurable" do
      measured = metrics([{"a", 0.7}, {"b", 0.3}])

      assert :none = Impasse.from_competition_metrics(measured)

      assert {:ok, %{type: :tie}} =
               Impasse.from_competition_metrics(measured, relative_margin_threshold: 0.9)
    end

    test "an unmeasurable distribution yields no impasse" do
      assert :none = Impasse.from_competition_metrics(%{source: :something_else})
      assert :none = Impasse.from_competition_metrics(metrics([]))
    end

    test "quiescence can be marked at construction" do
      assert {:ok, impasse} =
               Impasse.from_competition_metrics(metrics([{"a", 0.5}, {"b", 0.5}]),
                 quiescence: true
               )

      assert impasse.quiescence
    end

    test "from_rows/2 returns the impasse alongside the untouched metrics" do
      assert {:ok, impasse, measured} = Impasse.from_rows([{"a", 0.5}, {"b", 0.5}])
      assert impasse.type == :tie
      assert measured.status == :tied
      assert measured.source == :stage1_uncapped_softmax

      assert {:none, separated} = Impasse.from_rows([{"a", 0.99}, {"b", 0.01}])
      assert separated.status == :separated
    end
  end

  describe "substate_label/1 and resolver/1" do
    test "labels follow Soar's substate naming" do
      assert "selection" = Impasse.substate_label(Impasse.new(%{type: :tie}))
      assert "selection" = Impasse.substate_label(Impasse.new(%{type: :conflict}))

      assert "constraint-failure" =
               Impasse.substate_label(Impasse.new(%{type: :constraint_failure}))

      assert "operator-no-change" = Impasse.substate_label(Impasse.new(%{type: :no_change}))

      assert "state-no-change" =
               Impasse.substate_label(Impasse.new(%{type: :no_change, attribute: :state}))
    end

    test "each impasse type routes to a distinct subsystem" do
      assert :evaluate_candidates = Impasse.resolver(Impasse.new(%{type: :tie}))
      assert :revise_evidence = Impasse.resolver(Impasse.new(%{type: :conflict}))

      assert :surface_constraint =
               Impasse.resolver(Impasse.new(%{type: :constraint_failure}))

      assert :acquire_evidence = Impasse.resolver(Impasse.new(%{type: :no_change}))

      assert :request_clarification =
               Impasse.resolver(Impasse.new(%{type: :no_change, attribute: :state}))
    end
  end

  describe "helpers" do
    test "impasse?/1 recognizes only normalized impasses" do
      assert Impasse.impasse?(Impasse.new(%{type: :tie}))
      refute Impasse.impasse?(%{type: :tie})
      refute Impasse.impasse?(nil)
    end

    test "quiesce/1 marks exhaustion without changing anything else" do
      impasse = Impasse.new(%{type: :tie, items: [:a, :b]})
      quiesced = Impasse.quiesce(impasse)

      assert quiesced.quiescence
      assert quiesced.id == impasse.id
      assert quiesced.items == impasse.items
    end

    test "summary/1 is compact and includes the routing hint" do
      summary = Impasse.new(%{type: :conflict, items: [:a, :b]}) |> Impasse.summary()

      assert summary.type == :conflict
      assert summary.resolver == :revise_evidence
      assert summary.label == "selection"
      assert summary.item_count == 2
    end
  end

  describe "emit/1" do
    test "emits [:brain, :impasse, :detected] and returns the impasse" do
      handler = "impasse-test-#{System.unique_integer([:positive])}"
      parent = self()

      :telemetry.attach(
        handler,
        [:brain, :impasse, :detected],
        fn event, measurements, metadata, _cfg ->
          send(parent, {:telemetry, event, measurements, metadata})
        end,
        nil
      )

      on_exit(fn -> :telemetry.detach(handler) end)

      impasse = Impasse.new(%{type: :tie, items: [:a, :b], source: :preferences})

      assert ^impasse = Impasse.emit(impasse)

      assert_receive {:telemetry, [:brain, :impasse, :detected], measurements, metadata}
      assert measurements.count == 1
      assert measurements.item_count == 2
      assert metadata.type == :tie
      assert metadata.choices == :multiple
      assert metadata.resolver == :evaluate_candidates
      assert metadata.substate_label == "selection"
      assert metadata.v == 1
    end
  end
end
