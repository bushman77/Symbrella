defmodule Brain.Hippocampus.SurfaceRecallTest do
  use ExUnit.Case, async: true
  alias Brain.Hippocampus.{SurfaceRecall, Window}

  defp episode(sentence, session, norms, outcome \\ nil) do
    %{slate: %{}, norms: MapSet.new(norms),
      meta: %{sentence: sentence, session_id: session, comprehension_outcome: outcome}}
  end

  test "legacy surface-only term can be recovered without promoting a lexical winner" do
    original = episode("I have a Veltrion in my pocket.", "s", ~w(a have i in my pocket))
    before = [{1, original}]
    result = SurfaceRecall.observe("Where is the VELTRION?", "s", before, 0)
    assert result.status == :hit
    assert result.shadow_candidate_count == 1
    assert result.prior_unknown_count == 1
    assert result.legacy_attached_count == 0
    refute MapSet.member?(original.norms, "veltrion")
    assert SurfaceRecall.observe("Where is the Veltrion?", "other", before, 0).status == :miss
    assert SurfaceRecall.observe("Veltrion", nil, before, 0).status == :no_session
    assert SurfaceRecall.observe("pocket", "s", before, 1).status == :miss
  end

  test "surface match is exact, bounded, and typed memories are excluded" do
    original = episode("a florgix", "s", ["a"], :provisional)
    typed = put_in(original, [:meta, :kind], :fact)
    window = [{99, typed} | for(n <- 1..5, do: {n, original})]
    result = SurfaceRecall.observe("florgix", "s", window, 0)
    assert result.matching_episode_count == 5
    assert result.shadow_candidate_count == 3
    assert result.prior_provisional_count == 3
    assert SurfaceRecall.observe("florg", "s", window, 0).status == :miss
    assert SurfaceRecall.observe("?!", "s", window, 0).status == :no_cues
    assert SurfaceRecall.receipt(%{version: 2, status: :hit}) == %{}
  end

  test "different unknown words and sessions cannot collapse under the same norms" do
    a = episode("I have a Veltrion.", "s", ~w(i have a))
    b = episode("I have a Florgix.", "s", ~w(i have a))
    c = episode("I have a Florgix.", "other", ~w(i have a))
    window = [] |> Window.append_or_refresh_head(a, 10)
      |> Window.append_or_refresh_head(b, 10)
      |> Window.append_or_refresh_head(c, 10)

    assert length(window) == 3
    assert length(Window.append_or_refresh_head(window, c, 10)) == 3
    revised = put_in(c, [:meta, :comprehension_outcome], :provisional)
    assert length(Window.append_or_refresh_head(window, revised, 10)) == 4
  end
end
