defmodule Brain.Hippocampus.RelevanceShadowTest do
  use ExUnit.Case, async: true

  alias Brain.Hippocampus.{Recall, Scoring, Window}

  defp episode(now, age, words, session, id, scope \\ %{}) do
    {now - age, %{norms: MapSet.new(words), slate: %{},
      meta: %{session_id: session, episode_id: id, scope: scope}}}
  end

  defp options(extra \\ []) do
    Keyword.merge([limit: 1, ignore_head: :never, half_life_ms: 300_000,
      relevance_shadow: true, relevance_shadow_session: "same-session",
      relevance_weight: 0.85], extra)
  end

  test "relevance floor preserves old matches and never rewards unrelated episodes" do
    assert_in_delta Scoring.relevance_first_score(0.9, 0.0, 0.85), 0.765, 1.0e-12
    assert Scoring.relevance_first_score(0.0, 1.0, 0.85) == 0.0
    assert_in_delta Scoring.relevance_first_score(0.9, 0.25, 0.0), 0.225, 1.0e-12
    assert Scoring.relevance_first_score(0.9, 0.0, 1.0) == 0.9
    assert Scoring.relevance_weight(-1) == 0.85
    assert Scoring.relevance_weight(:invalid) == 0.85
  end

  test "old highly relevant candidate outranks recent weak match in live recall" do
    now = System.system_time(:millisecond)
    window = [
      episode(now, 0, ["coin", "apple", "tree", "cat"], "same-session", 1),
      episode(now, 86_400_000, ["coin", "box"], "same-session", 2),
      episode(now, 0, ["unrelated"], "same-session", 3)
    ]

    {live, _, meta} = Recall.run(["coin", "box"], window, options())
    {without_shadow, _, _} = Recall.run(["coin", "box"], window, options(relevance_shadow: false))
    assert [%{episode: %{meta: %{episode_id: 2}}, score: score}] = live
    assert_in_delta score, 0.85, 1.0e-10
    assert Enum.map(live, & &1.episode) == Enum.map(without_shadow, & &1.episode)

    receipt = meta.relevance_shadow
    assert receipt.live_influence == :applied_to_memory_ranking
    assert receipt.candidate_count == 2
    assert receipt.legacy_top == [1]
    assert receipt.proposed_top == [2]
    assert receipt.top_changed?
    assert [%{episode_id: 2, legacy_rank: 2, proposed_rank: 1, live_returned_rank: 1} = old | _] = receipt.candidates
    assert old.legacy_score < 0.0001
    assert_in_delta old.proposed_score, 0.85, 1.0e-10
    refute Map.has_key?(old, :episode)
  end

  test "same-session and existing scope filters are enforced in both diagnostic rankings" do
    now = System.system_time(:millisecond)
    window = [
      episode(now, 0, ["coin"], "different-session", 11, %{tenant: "a"}),
      episode(now, 0, ["coin"], "same-session", 12, %{tenant: "b"}),
      episode(now, 0, ["coin"], "same-session", 13, %{tenant: "a"})
    ]

    {live, _, meta} = Recall.run(["coin"], window, options(scope: %{tenant: "a", session_id: "same-session"}))
    assert [%{episode: %{meta: %{episode_id: 13}}}] = live
    assert [%{episode_id: 13}] = meta.relevance_shadow.candidates
    assert meta.relevance_shadow.legacy_top == [3]
    assert meta.relevance_shadow.proposed_top == [3]
    refute Map.has_key?(meta.relevance_shadow, :session_id)
  end

  test "no session, no cues, and no eligible candidates are explicit" do
    now = System.system_time(:millisecond)
    window = [episode(now, 0, ["coin"], "same-session", 1)]
    {_, _, no_session} = Recall.run(["coin"], window, options(relevance_shadow_session: nil))
    {_, _, no_cues} = Recall.run([], window, options())
    {_, _, no_candidates} = Recall.run(["box"], window, options())
    assert no_session.relevance_shadow.status == :no_session
    assert no_cues.relevance_shadow.status == :no_cues
    assert no_candidates.relevance_shadow.status == :no_candidates
  end

  test "zero relevance weight reproduces legacy ranking" do
    now = System.system_time(:millisecond)
    window = [
      episode(now, 0, ["coin", "other"], "same-session", 1),
      episode(now, 300_000, ["coin"], "same-session", 2)
    ]
    {_, _, meta} = Recall.run(["coin"], window, options(relevance_weight: 0.0))
    assert meta.relevance_shadow.legacy_top == meta.relevance_shadow.proposed_top
    for candidate <- meta.relevance_shadow.candidates do
      assert candidate.legacy_score == candidate.proposed_score
    end
  end

  test "attachment passes relevance-ranked episodes through the existing evidence path" do
    now = System.system_time(:millisecond)
    window = [episode(now, 0, ["coin", "other"], "same-session", 1),
      episode(now, 86_400_000, ["coin"], "same-session", 2)]
    state = %{window: window, opts: %{recall_limit: 1, min_jaccard: 0.0,
      half_life_ms: 300_000, relevance_shadow_enabled: true, relevance_weight: 0.85}}
    si = %{session_id: "same-session", evidence: %{}}
    opts = %{cues: ["coin"]}
    assert {:reply, result, next} = Brain.Hippocampus.handle_call({:attach, si, opts}, self(), state)
    assert next.last_relevance_shadow.status == :compared
    assert [%{episode: %{meta: %{episode_id: 2}}}] = result.evidence.episodes
    assert Map.keys(result.evidence) == [:episodes]
    refute Map.has_key?(result, :relevance_shadow)
    assert {:reply, disabled_result, disabled} =
      Brain.Hippocampus.handle_call({:attach, si, opts}, self(),
        put_in(state, [:opts, :relevance_shadow_enabled], false))
    assert disabled.last_relevance_shadow.status == :disabled
    assert Enum.map(result.evidence.episodes, & &1.episode) ==
      Enum.map(disabled_result.evidence.episodes, & &1.episode)
  end

  test "warm-start preserves original UTC age and distinct persisted IDs" do
    old_at = ~N[2026-11-01 12:00:00.123456]
    newer_at = ~U[2026-12-01 12:00:00.456Z]
    older = %{norms: MapSet.new(["coin"]), slate: %{}, meta: %{episode_id: 1, inserted_at: old_at}}
    newer = %{norms: MapSet.new(["coin"]), slate: %{}, meta: %{episode_id: 2, inserted_at: newer_at}}
    invalid = %{norms: MapSet.new(["coin"]), slate: %{}, meta: %{episode_id: 3, inserted_at: nil}}
    assert [{new_ms, ^newer}, {old_ms, ^older}] = Window.restore_persisted([older, invalid, newer], 300)
    assert new_ms == DateTime.to_unix(newer_at, :millisecond)
    assert old_ms == DateTime.to_unix(DateTime.from_naive!(old_at, "Etc/UTC"), :millisecond)
    assert new_ms - old_ms > 86_400_000
    assert [{^new_ms, ^newer}] = Window.restore_persisted([older, newer], 1)
  end
end
