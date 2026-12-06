defmodule Brain.Camera do
  @moduledoc """
  Minimal camera sensor process for Symbrella.

  This module captures still frames from a configured camera source and keeps
  metadata about the latest captured frame. It does not interpret images and it
  does not mutate working memory. Higher-level vision/perception modules should
  consume the emitted telemetry or call `latest/0`.
  """

  use GenServer
  require Logger

  alias Brain.Camera.PreviewStream

  @defaults [
    enabled?: false,
    ffmpeg: "ffmpeg",
    source: {:v4l2, "/dev/video1"},
    input_format: "yuyv422",
    video_size: "1280x720",
    interval_ms: 1_000,
    output_path: "priv/latest.jpg",
    timeout_ms: 8_000,
    loglevel: "warning"
  ]

  defstruct enabled: false,
            ffmpeg: "ffmpeg",
            source: {:v4l2, "/dev/video1"},
            input_format: "yuyv422",
            video_size: "1280x720",
            interval_ms: 1_000,
            output_path: "priv/latest.jpg",
            timeout_ms: 8_000,
            loglevel: "warning",
            latest: nil,
            last_error: nil,
            capture_count: 0,
            failure_count: 0,
            timer_ref: nil,
            preview?: false,
            stream_port: nil,
            stream_buffer: <<>>,
            stream_started_ms: nil

  # ── Public API ────────────────────────────────────────────────────────────

  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @doc "Read the newest fresh preview JPEG without blocking the camera process."
  def preview, do: PreviewStream.latest()

  def preview_enabled? do
    opts = Application.get_env(:brain, __MODULE__, []) |> to_keyword()
    truthy?(Keyword.get(opts, :enabled?, false)) and
      truthy?(Keyword.get(opts, :preview?, false))
  end

  def latest do
    call_if_running(:latest)
  end

  def status do
    call_if_running(:status)
  end

  def capture_now do
    call_if_running(:capture_now, 15_000)
  end

  # ── GenServer callbacks ───────────────────────────────────────────────────

  @impl true
  def init(opts) do
    state =
      opts
      |> normalize_config()
      |> ensure_output_dir()

    state =
      if state.enabled do
        if state.preview? do
          PreviewStream.create_table()
          send(self(), :stream_connect)
          Process.send_after(self(), :stream_watchdog, 3_000)
          schedule_capture(state, state.interval_ms)
        else
          schedule_capture(state, 0)
        end
      else
        state
      end

    {:ok, state}
  end

  @impl true
  def handle_call(:latest, _from, state) do
    {:reply, state.latest, state}
  end

  def handle_call(:status, _from, state) do
    {:reply, status_map(state), state}
  end

  def handle_call(:capture_now, _from, state) do
    {reply, state} = capture_frame(state)
    {:reply, reply, state}
  end

  @impl true
  def handle_info(:capture, state) do
    {_reply, state} = capture_frame(state)
    {:noreply, schedule_capture(state, state.interval_ms)}
  end

  # ── Shared preview transport ────────────────────────────────────────────

  def handle_info(:stream_connect, %{preview?: true, stream_port: nil} = state) do
    case PreviewStream.open(state.ffmpeg, state.source) do
      {:ok, port} ->
        {:noreply, %{state | stream_port: port, stream_buffer: <<>>,
                            stream_started_ms: System.monotonic_time(:millisecond)}}
      {:error, _reason} ->
        Process.send_after(self(), :stream_connect, 1_000)
        {:noreply, state}
    end
  end

  def handle_info({port, {:data, chunk}}, %{stream_port: port} = state) when is_port(port) do
    case PreviewStream.feed(state.stream_buffer, chunk) do
      {:ok, frames, remainder} ->
        case List.last(frames) do
          nil -> :ok
          jpeg -> PreviewStream.put(jpeg)
        end
        {:noreply, %{state | stream_buffer: remainder}}
      {:error, _reason} ->
        {:noreply, reconnect_stream(state)}
    end
  end

  def handle_info({port, {:exit_status, _}}, %{stream_port: port} = state) when is_port(port),
    do: {:noreply, reconnect_stream(state)}

  def handle_info(:stream_watchdog, %{preview?: true} = state) do
    state =
      if is_port(state.stream_port) and
           System.monotonic_time(:millisecond) - state.stream_started_ms > 10_000 and
           match?({:error, _}, PreviewStream.latest()) do
        reconnect_stream(state)
      else
        state
      end

    Process.send_after(self(), :stream_watchdog, 3_000)
    {:noreply, state}
  end

  def handle_info(_message, state), do: {:noreply, state}

  @impl true
  def terminate(_reason, state) do
    PreviewStream.close(state.stream_port)
    :ok
  end

  defp reconnect_stream(state) do
    PreviewStream.close(state.stream_port)
    PreviewStream.clear()
    Process.send_after(self(), :stream_connect, 1_000)
    %{state | stream_port: nil, stream_buffer: <<>>, stream_started_ms: nil}
  end

  # ── Capture pipeline ───────────────────────────────────────────────────────

  # The stream owns the only upstream connection in preview mode. Existing
  # periodic sensory capture samples its latest frame and keeps P-062 semantics.
  defp capture_frame(%{preview?: true} = state) do
    started_at = System.monotonic_time(:millisecond)
    temporary = state.output_path <> ".#{System.unique_integer([:positive, :monotonic])}.jpg"

    try do
      with {:ok, jpeg} <- PreviewStream.latest(),
           :ok <- File.write(temporary, jpeg, [:binary, :exclusive]),
           {:ok, digest} <- publish_capture(temporary, state.output_path) do
        duration_ms = System.monotonic_time(:millisecond) - started_at
        handle_capture_result(state, 0, "", duration_ms, digest)
      else
        {:error, reason} ->
          duration_ms = System.monotonic_time(:millisecond) - started_at
          handle_capture_error(state, reason, "", duration_ms)
      end
    after
      File.rm(temporary)
    end
  end

  defp capture_frame(state) do
    started_at = System.monotonic_time(:millisecond)

    case build_ffmpeg_args(state) do
      {:ok, args} ->
        temporary = state.output_path <> ".#{System.unique_integer([:positive, :monotonic])}.jpg"

        try do
          args = List.replace_at(args, -1, temporary)
          {output, status} = run_capture_command(state.ffmpeg, args, state.timeout_ms)
          duration_ms = System.monotonic_time(:millisecond) - started_at

          if status == 0 do
            case publish_capture(temporary, state.output_path) do
              {:ok, digest} -> handle_capture_result(state, 0, output, duration_ms, digest)
              {:error, reason} -> handle_capture_error(state, reason, output, duration_ms)
            end
          else
            handle_capture_result(state, status, output, duration_ms, nil)
          end
        after
          File.rm(temporary)
        end

      {:error, reason} ->
        duration_ms = System.monotonic_time(:millisecond) - started_at
        handle_capture_error(state, reason, "", duration_ms)
    end
  end

  # Never publish an old JPEG after a failed capture.
  defp publish_capture(temporary, destination) do
    with {:ok, %File.Stat{size: size}} when size > 0 and size <= 8_388_608 <- File.stat(temporary),
         {:ok, bytes} when byte_size(bytes) == size <- File.read(temporary),
         :ok <- File.rename(temporary, destination) do
      {:ok, Base.encode16(:crypto.hash(:sha256, bytes), case: :lower)}
    else
      {:error, reason} -> {:error, {:publish_capture, reason}}
      _ -> {:error, :invalid_capture_size}
    end
  end

  defp handle_capture_result(state, 0, output, duration_ms, digest) do
    case File.stat(state.output_path) do
      {:ok, %File.Stat{size: size}} when size > 0 ->
        frame =
          frame_metadata(state, size, duration_ms)
          |> Map.put(:frame_id, System.unique_integer([:positive, :monotonic]))
          |> Map.put(:sha256, digest)
          |> Map.put(:dimensions_status, :configured)

        emit(
          [:brain, :camera, :frame],
          %{
            count: state.capture_count + 1,
            duration_ms: duration_ms,
            size_bytes: size
          },
          frame
        )

        state = %{
          state
          | latest: frame,
            last_error: nil,
            capture_count: state.capture_count + 1
        }

        {{:ok, frame}, state}

      {:ok, %File.Stat{size: size}} ->
        handle_capture_error(state, {:empty_output_file, size}, output, duration_ms)

      {:error, reason} ->
        handle_capture_error(state, {:missing_output_file, reason}, output, duration_ms)
    end
  end

  defp handle_capture_result(state, 124, output, duration_ms, _digest) do
    handle_capture_error(state, :timeout, output, duration_ms)
  end

  defp handle_capture_result(state, status, output, duration_ms, _digest) do
    handle_capture_error(state, {:ffmpeg_exit, status}, output, duration_ms)
  end

  defp handle_capture_error(state, reason, output, duration_ms) do
    error = %{
      source: source_metadata(state.source),
      path: state.output_path,
      reason: reason,
      output: trim_output(output),
      occurred_at_ms: System.system_time(:millisecond),
      duration_ms: duration_ms
    }

    emit(
      [:brain, :camera, :error],
      %{
        count: state.failure_count + 1,
        duration_ms: duration_ms
      },
      error
    )

    Logger.debug(fn ->
      "Brain.Camera capture failed: #{inspect(reason)} #{trim_output(output)}"
    end)

    state = %{
      state
      | last_error: error,
        failure_count: state.failure_count + 1
    }

    {{:error, error}, state}
  end

  # ── ffmpeg command construction ───────────────────────────────────────────

  defp build_ffmpeg_args(%{source: {:mjpeg_url, url}} = state) when is_binary(url) do
    {:ok,
     [
       "-y",
       "-hide_banner",
       "-loglevel",
       state.loglevel,
       "-i",
       url,
       "-t",
       "3",
       "-vf",
       "fps=1",
       "-update",
       "1",
       "-q:v",
       "2",
       state.output_path
     ]}
  end

  defp build_ffmpeg_args(%{source: source}) do
    {:error, {:unsupported_camera_source, source}}
  end

  defp run_capture_command(ffmpeg, args, timeout_ms) do
    seconds = timeout_seconds(timeout_ms)

    System.cmd(
      "timeout",
      ["#{seconds}s", ffmpeg | args],
      stderr_to_stdout: true
    )
  rescue
    error ->
      {Exception.message(error), 127}
  end

  # ── Metadata ───────────────────────────────────────────────────────────────

  defp frame_metadata(state, size_bytes, duration_ms) do
    {width, height} = parse_video_size(state.video_size)

    %{
      kind: :camera_frame,
      source: source_metadata(state.source),
      path: state.output_path,
      width: width,
      height: height,
      input_format: state.input_format,
      video_size: state.video_size,
      size_bytes: size_bytes,
      captured_at_ms: System.system_time(:millisecond),
      duration_ms: duration_ms
    }
  end

  defp source_metadata({:v4l2, device}) do
    %{
      type: :v4l2,
      device: device
    }
  end

  defp source_metadata({:mjpeg_url, url}) do
    %{
      type: :mjpeg_url,
      url: url
    }
  end

  defp source_metadata(source) do
    %{
      type: :unknown,
      value: inspect(source)
    }
  end

  defp status_map(state) do
    %{
      enabled?: state.enabled,
      preview?: state.preview?,
      source: source_metadata(state.source),
      input_format: state.input_format,
      video_size: state.video_size,
      interval_ms: state.interval_ms,
      output_path: state.output_path,
      timeout_ms: state.timeout_ms,
      capture_count: state.capture_count,
      failure_count: state.failure_count,
      latest: state.latest,
      last_error: state.last_error
    }
  end

  # ── Config / lifecycle helpers ─────────────────────────────────────────────

  defp normalize_config(opts) do
    opts = to_keyword(opts)
    config = Keyword.merge(@defaults, opts)

    %__MODULE__{
      enabled: truthy?(Keyword.get(config, :enabled?, false)),
      preview?: truthy?(Keyword.get(config, :preview?, false)),
      ffmpeg: Keyword.get(config, :ffmpeg, "ffmpeg"),
      source: Keyword.get(config, :source, {:v4l2, "/dev/video1"}),
      input_format: Keyword.get(config, :input_format, "yuyv422"),
      video_size: Keyword.get(config, :video_size, "1280x720"),
      interval_ms: positive_integer(Keyword.get(config, :interval_ms), 1_000),
      output_path: Keyword.get(config, :output_path, "priv/latest.jpg"),
      timeout_ms: positive_integer(Keyword.get(config, :timeout_ms), 8_000),
      loglevel: Keyword.get(config, :loglevel, "warning")
    }
  end

  defp ensure_output_dir(%{output_path: output_path} = state) when is_binary(output_path) do
    output_path
    |> Path.dirname()
    |> File.mkdir_p()

    state
  end

  defp ensure_output_dir(state), do: state

  defp schedule_capture(state, delay_ms) do
    ref = Process.send_after(self(), :capture, non_negative_integer(delay_ms, 1_000))
    %{state | timer_ref: ref}
  end

  defp call_if_running(message, timeout \\ 5_000) do
    case Process.whereis(__MODULE__) do
      nil -> {:error, :not_started}
      _pid -> GenServer.call(__MODULE__, message, timeout)
    end
  end

  defp emit(event, measurements, metadata) do
    if Code.ensure_loaded?(:telemetry) do
      :telemetry.execute(event, measurements, metadata)
    else
      :ok
    end
  end

  defp parse_video_size(size) when is_binary(size) do
    case String.split(size, "x", parts: 2) do
      [width_text, height_text] ->
        with {width, ""} <- Integer.parse(width_text),
             {height, ""} <- Integer.parse(height_text) do
          {width, height}
        else
          _ -> {nil, nil}
        end

      _ ->
        {nil, nil}
    end
  end

  defp parse_video_size(_), do: {nil, nil}

  defp timeout_seconds(ms) when is_integer(ms) and ms > 0 do
    (ms + 999)
    |> div(1_000)
    |> max(1)
  end

  defp timeout_seconds(_), do: 8

  defp positive_integer(value, _fallback) when is_integer(value) and value > 0, do: value
  defp positive_integer(_value, fallback), do: fallback

  defp non_negative_integer(value, _fallback) when is_integer(value) and value >= 0, do: value
  defp non_negative_integer(_value, fallback), do: fallback

  defp truthy?(value) when value in [true, "true", "1", 1, true, :on, "on", :yes, "yes"], do: true
  defp truthy?(_), do: false

  defp to_keyword(opts) when is_list(opts), do: opts
  defp to_keyword(opts) when is_map(opts), do: Map.to_list(opts)
  defp to_keyword(_), do: []

  defp trim_output(output) when is_binary(output) do
    output
    |> String.trim()
    |> String.slice(0, 2_000)
  end

  defp trim_output(_), do: ""
end
