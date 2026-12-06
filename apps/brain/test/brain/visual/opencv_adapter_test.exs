defmodule Brain.Visual.OpenCVAdapterTest do
  use ExUnit.Case, async: true
  alias Brain.Visual.OpenCVAdapter

  test "decodes a bounded nonsemantic feature record" do
    grid = :binary.copy(<<128>>, 64)
    values = [500_000, 100_000, 0, 800_000, 200_000, 100_000] ++ List.duplicate(0, 12)
    metrics = for value <- values, into: <<>>, do: <<value::unsigned-big-32>>
    assert {:ok, %{grid: ^grid, method: :opencv_v1, features: features}} =
             OpenCVAdapter.decode(<<"CV01", 1280::32, 720::32, grid::binary, metrics::binary>>)
    assert features.actual_width == 1280
    assert features.actual_height == 720
    assert features.edge_density == 0.1
    assert features.mean_rgb.red == 0.8
    assert length(features.hue_histogram) == 12
    refute Map.has_key?(features, :labels)
  end

  test "rejects malformed, oversize and out-of-range records" do
    grid = :binary.copy(<<0>>, 64)
    metrics = :binary.copy(<<0::32>>, 18)
    assert {:error, :invalid_opencv_record} = OpenCVAdapter.decode("invalid")
    assert {:error, :invalid_opencv_record} =
             OpenCVAdapter.decode(<<"CV01", 10000::32, 10000::32, grid::binary, metrics::binary>>)
    bad = <<1_000_001::32, (:binary.copy(<<0::32>>, 17))::binary>>
    assert {:error, :invalid_opencv_metric} =
             OpenCVAdapter.decode(<<"CV01", 1280::32, 720::32, grid::binary, bad::binary>>)
  end
end
