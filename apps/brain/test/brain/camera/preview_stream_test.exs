defmodule Brain.Camera.PreviewStreamTest do
  use ExUnit.Case, async: false
  alias Brain.Camera.PreviewStream

  @jpeg <<255, 216, 1, 2, 3, 255, 217>>

  test "parses fragmented multipart headers and JPEG bodies" do
    data = part(@jpeg) <> "\r\n--symbrella\r\n"
    chunks = for <<byte <- data>>, do: <<byte>>
    {frames, rest} =
      Enum.reduce(chunks, {[], <<>>}, fn chunk, {frames, rest} ->
        assert {:ok, next, remaining} = PreviewStream.feed(rest, chunk)
        {frames ++ next, remaining}
      end)
    assert frames == [@jpeg]
    assert rest == "--symbrella\r\n"
  end

  test "parses multiple frames and rejects oversize or malformed data" do
    assert {:ok, [@jpeg, @jpeg], ""} =
      PreviewStream.feed(<<>>, part(@jpeg) <> "\r\n" <> part(@jpeg))
    assert {:error, :invalid_preview_header} =
      PreviewStream.feed(<<>>, "--symbrella\r\nContent-length: 9000000\r\n\r\n")
    assert {:error, :invalid_preview_jpeg} =
      PreviewStream.feed(<<>>, part("not jpeg"))
  end

  test "latest slot is fresh, overwritten rather than accumulated, and expires" do
    PreviewStream.create_table()
    assert {:error, :preview_unavailable} = PreviewStream.latest()
    :ok = PreviewStream.put(@jpeg)
    assert {:ok, @jpeg} = PreviewStream.latest()
    replacement = <<255, 216, 9, 255, 217>>
    :ok = PreviewStream.put(replacement)
    assert {:ok, ^replacement} = PreviewStream.latest()
    assert :ets.info(:symbrella_camera_preview, :size) == 1
    :ets.insert(:symbrella_camera_preview, {:latest, System.monotonic_time(:millisecond) - 4_000, @jpeg})
    assert {:error, :stale_preview} = PreviewStream.latest()
    PreviewStream.clear()
    assert {:error, :preview_unavailable} = PreviewStream.latest()
  end

  defp part(jpeg),
    do: "--symbrella\r\nContent-type: image/jpeg\r\nContent-length: #{byte_size(jpeg)}\r\n\r\n" <> jpeg
end
