defmodule Brain.Camera.PreviewStream do
  @moduledoc """
  One optional FFmpeg MJPEG transport for the camera preview and sensory sampler.
  Only the camera owner writes the bounded latest-frame ETS slot; no video
  history, client-triggered camera connections, or semantic processing.
  """
  @table :symbrella_camera_preview
  @boundary "--symbrella\r\n"
  @max_frame 8_388_608
  @max_age_ms 3_000

  def create_table do
    :ets.new(@table, [:named_table, :set, :protected, read_concurrency: true])
  end

  def put(jpeg) when is_binary(jpeg) do
    :ets.insert(@table, {:latest, System.monotonic_time(:millisecond), :binary.copy(jpeg)})
    :ok
  end

  def clear, do: :ets.delete_all_objects(@table)

  def latest do
    case :ets.lookup(@table, :latest) do
      [{:latest, received, jpeg}] ->
        if System.monotonic_time(:millisecond) - received <= @max_age_ms,
          do: {:ok, jpeg},
          else: {:error, :stale_preview}

      [] -> {:error, :preview_unavailable}
    end
  rescue
    ArgumentError -> {:error, :preview_unavailable}
  end

  def open(ffmpeg, {:mjpeg_url, url}) when is_binary(url) and url != "" do
    case System.find_executable(ffmpeg) do
      nil -> {:error, :ffmpeg_unavailable}
      executable ->
        args = [
          "-hide_banner", "-loglevel", "error", "-nostdin",
          "-rw_timeout", "5000000", "-i", url, "-an", "-vf", "fps=5",
          "-c:v", "mjpeg", "-threads", "1", "-q:v", "5",
          "-f", "mpjpeg", "-boundary_tag", "symbrella", "pipe:1"
        ]

        {:ok, Port.open({:spawn_executable, executable},
          [:binary, :exit_status, :use_stdio, :hide, args: args])}
    end
  rescue
    ArgumentError -> {:error, :ffmpeg_start_failed}
    ErlangError -> {:error, :ffmpeg_start_failed}
  end

  def open(_, _), do: {:error, :unsupported_preview_source}

  def close(port) when is_port(port) do
    Port.close(port)
    :ok
  rescue
    ArgumentError -> :ok
  end

  def close(_), do: :ok

  @doc "Incrementally parse FFmpeg's length-delimited multipart JPEG output."
  def feed(buffer, chunk) when is_binary(buffer) and is_binary(chunk) do
    if byte_size(buffer) + byte_size(chunk) <= @max_frame * 2 + 512 do
      parse(buffer <> chunk, [])
    else
      {:error, :preview_buffer_limit}
    end
  end

  defp parse(<<"\r\n", rest::binary>>, frames), do: parse(rest, frames)

  defp parse(buffer, frames) do
    case :binary.match(buffer, "\r\n\r\n") do
      :nomatch when byte_size(buffer) <= 256 ->
        {:ok, Enum.reverse(frames), :binary.copy(buffer)}

      :nomatch ->
        {:error, :invalid_preview_header}

      {offset, 4} when offset <= 256 ->
        <<header::binary-size(^offset), "\r\n\r\n", body::binary>> = buffer

        with true <- String.starts_with?(header, @boundary),
             [_, digits] <- Regex.run(~r/(?:^|\r\n)Content-length: ([0-9]+)$/im, header),
             {size, ""} when size >= 4 and size <= @max_frame <- Integer.parse(digits) do
          if byte_size(body) < size do
            {:ok, Enum.reverse(frames), :binary.copy(buffer)}
          else
            <<jpeg::binary-size(^size), rest::binary>> = body

            if jpeg?(jpeg) do
              parse(rest, [:binary.copy(jpeg) | frames])
            else
              {:error, :invalid_preview_jpeg}
            end
          end
        else
          _ -> {:error, :invalid_preview_header}
        end

      _ -> {:error, :invalid_preview_header}
    end
  end

  defp jpeg?(<<255, 216, _::binary>> = jpeg),
    do: binary_part(jpeg, byte_size(jpeg) - 2, 2) == <<255, 217>>

  defp jpeg?(_), do: false
end
