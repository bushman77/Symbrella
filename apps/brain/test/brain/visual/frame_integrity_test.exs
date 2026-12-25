defmodule Brain.Visual.FrameIntegrityTest do
  use ExUnit.Case, async: false
  alias Brain.Visual.Cortex

  test "rejects stale frame bytes and decodes an immutable snapshot" do
    path = Path.join(System.tmp_dir!(), "symbrella-visual-#{System.unique_integer([:positive])}.jpg")
    File.write!(path, "current")
    on_exit(fn -> File.rm(path) end)
    parent = self()
    sampler = fn snapshot ->
      send(parent, {:sampled, snapshot, File.read!(snapshot)})
      {:ok, %{grid: :binary.copy(<<128>>, 64), method: :opencv_v1,
              features: %{actual_width: 1280, actual_height: 720}}}
    end
    {:ok, cortex} = start_supervised({Cortex, name: nil, sampler: sampler})
    digest = fn bytes -> Base.encode16(:crypto.hash(:sha256, bytes), case: :lower) end
    observation = %{kind: :visual_observation, source: :camera, decoder: :none,
                    decoded?: false, frame_path: path, frame_id: 7,
                    frame_sha256: digest.("old")}
    :telemetry.execute([:brain, :visual_observation], %{}, observation)
    assert Cortex.status(cortex).failure_count == 1
    refute_received {:sampled, _, _}
    assert Cortex.latest(cortex) == nil

    :telemetry.execute([:brain, :visual_observation], %{},
      %{observation | frame_sha256: digest.("current")})
    assert_receive {:sampled, snapshot, "current"}, 1000
    assert snapshot != path
    assert %{frame_id: 7, method: :opencv_v1, semantic_status: :uninterpreted,
             decoded?: false, sensory_metrics: %{actual_width: 1280}} = Cortex.latest(cortex)
    refute File.exists?(snapshot)
  end
end
