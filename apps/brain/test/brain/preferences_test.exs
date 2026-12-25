defmodule Brain.PreferencesTest do
  use ExUnit.Case, async: true

  alias Brain.Preferences

  defp winner({:ok, item, _trace}), do: item
  defp winner(other), do: other

  describe "selection" do
    test "a sole acceptable candidate wins" do
      assert :a = winner(Preferences.resolve([Preferences.acceptable(:a)]))
    end

    test "better resolves a two-way slate" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.better(:a, :b)
      ]

      assert :a = winner(Preferences.resolve(prefs))
    end

    test "worse is the inverse of better" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.worse(:a, :b)
      ]

      assert :b = winner(Preferences.resolve(prefs))
    end

    test "best narrows the slate before indifference is considered" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.acceptable(:c),
        Preferences.best(:c)
      ]

      assert :c = winner(Preferences.resolve(prefs))
    end

    test "worst is eliminated when anything else survives" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.worst(:b)
      ]

      assert :a = winner(Preferences.resolve(prefs))
    end

    test "require overrides a contrary better preference" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.better(:a, :b),
        Preferences.require_item(:b)
      ]

      assert :b = winner(Preferences.resolve(prefs))
    end

    test "a require does not need a separate acceptable" do
      assert :a = winner(Preferences.resolve([Preferences.require_item(:a)]))
    end

    test "numeric indifference selects the highest value deterministically" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.numeric(:a, 0.2),
        Preferences.numeric(:b, 0.8)
      ]

      assert :b = winner(Preferences.resolve(prefs))
    end

    test "flat indifference picks the first-seen candidate deterministically" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.indifferent(:a),
        Preferences.indifferent(:b)
      ]

      assert :a = winner(Preferences.resolve(prefs))
      assert :a = winner(Preferences.resolve(prefs))
    end

    test "binary indifference is enough to avoid a tie" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        %{type: :indifferent_pair, item: :a, other: :b}
      ]

      assert {:ok, selected, _trace} = Preferences.resolve(prefs)
      assert selected in [:a, :b]
    end

    test "random policy stays inside the indifferent set" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.indifferent(:a),
        Preferences.indifferent(:b)
      ]

      assert {:ok, selected, _trace} =
               Preferences.resolve(prefs, indifferent_policy: :random)

      assert selected in [:a, :b]
    end

    test "softmax policy stays inside the valued set" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.numeric(:a, 0.1),
        Preferences.numeric(:b, 0.9)
      ]

      assert {:ok, selected, _trace} =
               Preferences.resolve(prefs, indifferent_policy: {:softmax, 0.2})

      assert selected in [:a, :b]
    end

    test "the trace records how the winner was chosen" do
      prefs = [Preferences.acceptable(:a), Preferences.acceptable(:b), Preferences.best(:a)]

      assert {:ok, :a, trace} = Preferences.resolve(prefs)
      assert {:selected_by, :best} in trace
      assert Enum.any?(trace, fn entry -> match?({:candidates, _}, entry) end)
    end
  end

  describe "tie impasse" do
    test "two acceptables with nothing separating them tie" do
      prefs = [Preferences.acceptable(:a), Preferences.acceptable(:b)]

      assert {:impasse, impasse, _trace} = Preferences.resolve(prefs)
      assert impasse.type == :tie
      assert impasse.choices == :multiple
      assert impasse.attribute == :operator
      assert impasse.item_count == 2
      assert Enum.sort(impasse.items) == [:a, :b]
      assert impasse.reason == :no_separating_preference
    end

    test "multiple best-marked candidates still tie" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.acceptable(:c),
        Preferences.best(:a),
        Preferences.best(:b)
      ]

      assert {:impasse, impasse, _trace} = Preferences.resolve(prefs)
      assert impasse.type == :tie
      assert Enum.sort(impasse.items) == [:a, :b]
    end

    test "partial indifference does not count as mutual indifference" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.indifferent(:a)
      ]

      assert {:impasse, %{type: :tie}, _trace} = Preferences.resolve(prefs)
    end
  end

  describe "conflict impasse" do
    test "contradictory better preferences conflict rather than tie" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.better(:a, :b),
        Preferences.better(:b, :a)
      ]

      assert {:impasse, impasse, _trace} = Preferences.resolve(prefs)
      assert impasse.type == :conflict
      assert impasse.choices == :multiple
      assert impasse.reason == :dominance_cycle
    end

    test "a three-way dominance cycle conflicts" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.acceptable(:c),
        Preferences.better(:a, :b),
        Preferences.better(:b, :c),
        Preferences.better(:c, :a)
      ]

      assert {:impasse, %{type: :conflict}, _trace} = Preferences.resolve(prefs)
    end

    test "a partial cycle still yields a winner when something is undominated" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.acceptable(:c),
        Preferences.better(:b, :c),
        Preferences.better(:c, :b),
        Preferences.better(:a, :b)
      ]

      assert :a = winner(Preferences.resolve(prefs))
    end
  end

  describe "constraint failure impasse" do
    test "two distinct requires cannot both be satisfied" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.require_item(:a),
        Preferences.require_item(:b)
      ]

      assert {:impasse, impasse, _trace} = Preferences.resolve(prefs)
      assert impasse.type == :constraint_failure
      assert impasse.choices == :constraint_failure
      assert impasse.reason == :multiple_requires
    end

    test "requiring a prohibited item is unsatisfiable" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.require_item(:a),
        Preferences.prohibit(:a)
      ]

      assert {:impasse, impasse, _trace} = Preferences.resolve(prefs)
      assert impasse.type == :constraint_failure
      assert impasse.reason == :require_blocked
    end

    test "requiring a rejected item is unsatisfiable" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.require_item(:a),
        Preferences.reject(:a)
      ]

      assert {:impasse, %{type: :constraint_failure}, _trace} = Preferences.resolve(prefs)
    end
  end

  describe "no-change impasse" do
    test "an empty slate is a no-change" do
      assert {:impasse, impasse, _trace} = Preferences.resolve([])
      assert impasse.type == :no_change
      assert impasse.choices == :none
      assert impasse.item_count == 0
      assert impasse.reason == :no_candidates
    end

    test "rejecting every candidate is a no-change, not a tie" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.acceptable(:b),
        Preferences.reject(:a),
        Preferences.reject(:b)
      ]

      assert {:impasse, %{type: :no_change, reason: :no_candidates}, _trace} =
               Preferences.resolve(prefs)
    end

    test "prohibiting every candidate is a no-change" do
      prefs = [
        Preferences.acceptable(:a),
        Preferences.prohibit(:a)
      ]

      assert {:impasse, %{type: :no_change}, _trace} = Preferences.resolve(prefs)
    end

    test "the state attribute is carried into the impasse" do
      assert {:impasse, %{attribute: :state}, _trace} =
               Preferences.resolve([], attribute: :state)
    end
  end

  describe "malformed input" do
    test "preferences missing required fields are discarded" do
      prefs = [
        Preferences.acceptable(:a),
        %{type: :better, item: :a},
        %{type: :nonsense, item: :b},
        :not_a_preference
      ]

      assert :a = winner(Preferences.resolve(prefs))
    end

    test "a non-list slate impasses instead of raising" do
      assert {:impasse, %{type: :no_change, reason: :invalid_slate}, _trace} =
               Preferences.resolve(:nope)
    end

    test "self-referential dominance is ignored" do
      prefs = [Preferences.acceptable(:a), Preferences.better(:a, :a)]
      assert :a = winner(Preferences.resolve(prefs))
    end
  end

  describe "from_scores/2 bridge" do
    test "reproduces highest-score selection for a numeric slate" do
      prefs = Preferences.from_scores([{"dog|noun|1", 0.41}, {"dog|verb|1", 0.59}])

      assert "dog|verb|1" = winner(Preferences.resolve(prefs))
    end

    test "accepts maps carrying id and score" do
      prefs =
        Preferences.from_scores([
          %{id: "a", score: 0.2},
          %{id: "b", score: 0.7}
        ])

      assert "b" = winner(Preferences.resolve(prefs))
    end

    test "symbolic preferences layer on top of a numeric slate" do
      prefs =
        Preferences.from_scores([{"a", 0.9}, {"b", 0.1}]) ++
          [Preferences.prohibit("a")]

      assert "b" = winner(Preferences.resolve(prefs))
    end

    test "entries without an id are dropped" do
      prefs = Preferences.from_scores([%{score: 0.5}, {"a", 0.1}])
      assert "a" = winner(Preferences.resolve(prefs))
    end
  end
end
