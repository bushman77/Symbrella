defmodule Brain.Visual.BaselineTest do
  use ExUnit.Case, async: true

  alias Brain.Visual.Baseline

  defp sample(id, change, method \\ :opencv_v1) do
    %{frame_id: id, observed_at_ms: id * 10_000,
      analyzed_at_ms: id * 10_000 + 250, method: method,
      mean_luminance: 0.5, change_fraction: change,
      frame_path: "private/latest.jpg", image: <<1, 2, 3>>}
  end

  test "retains at most 60 successful scalar measurements with real elapsed span" do
    history = Enum.reduce(1..65, [], fn id, acc ->
      Baseline.append(acc, sample(id, 0.1))
    end)
    assert length(history) == Baseline.limit()
    assert hd(history).frame_id == 65
    assert List.last(history).frame_id == 6
    refute Map.has_key?(hd(history), :image)
    refute Map.has_key?(hd(history), :frame_path)
    summary = Baseline.summarize(history)
    assert summary.sample_count == 60
    assert summary.span_ms == 590_000
    assert summary.change.count == 60
  end

  test "empty and first sample do not fabricate a zero change" do
    assert Baseline.summarize([]).change == %{count: 0, min: nil, max: nil, mean: nil, stddev: nil}
    assert Baseline.summarize([sample(1, nil)]).change.count == 0
  end

  test "population statistics omit nil and separate sampling methods" do
    history = [sample(5, 0.4), sample(4, 0.2), sample(3, nil),
      sample(2, 0.9, :grayscale_8x8), sample(1, nil)]
    stats = Baseline.summarize(history).change
    assert stats.count == 2
    assert stats.min == 0.2
    assert stats.max == 0.4
    assert_in_delta stats.mean, 0.3, 1.0e-12
    assert_in_delta stats.stddev, 0.1, 1.0e-12
    assert Baseline.summarize([sample(1, 0.0)]).change.stddev == 0.0
  end
end
