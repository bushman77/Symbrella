defmodule Brain.Visual.Cortex do
  @moduledoc """
  First-stage visual cortex: pixel-derived, nonsemantic sensory features.

  Listens to raw camera observations and asks a sampler for an 8x8 grayscale
  thumbnail of the actual JPEG. The values support basic brightness and
  frame-to-frame change measurements. They do not establish objects, people,
  scene descriptions, or spatial relationships.

  Emits [:brain, :visual, :features] and publishes a :visual_features event
  to the Blackboard. It deliberately emits no curiosity proposal and no
  :visual_observation with decoded?: true. A future vision adapter may
  produce semantic observations with independent evidence and provenance.
  """

  use GenServer

  @observation_event [:brain, :visual_observation]
  @features_event [:brain, :visual, :features]
  @error_event [:brain, :visual, :error]
  @grid_width 8
  @pixel_count 64

  defstruct enabled?: true,
            telemetry_id: nil,
            sampler: Brain.Visual.LumaSampler,
            gate: nil,
            last_method: nil,
            count: 0,
            failure_count: 0,
            last_features: nil,
            last_error: nil,
            last_failure: nil,
            consecutive_successes: 0,
            sensory_history: [],
            last_grid: nil

  @doc "Starts a supervised visual cortex; :name can be nil for isolated tests."
  def start_link(opts \\ []) do
    opts = normalize_opts(opts)
    name = Keyword.get(opts, :name, __MODULE__)

    if name do
      GenServer.start_link(__MODULE__, opts, name: name)
    else
      GenServer.start_link(__MODULE__, opts)
    end
  end

  @doc "Latest pixel features, or nil before the first capture; never crashes when offline."
  def latest(server \\ __MODULE__), do: safe_call(server, :latest)

  @doc "Processing counters or {:error, :not_started} if its supervisor is offline."
  def status(server \\ __MODULE__), do: safe_call(server, :status)

  @doc false
  def handle_observation(_event, measurements, metadata, %{pid: pid, gate: gate})
      when is_pid(pid) do
    if :atomics.compare_exchange(gate, 1, 0, 1) == :ok do
      send(pid, {:visual_observation, measurements, metadata})
    else
      :atomics.add_get(gate, 2, 1)
    end

    :ok
  end

  def handle_observation(_, _, _, _), do: :ok

  @impl true
  def init(opts) do
    state = %__MODULE__{
      enabled?: Keyword.get(opts, :enabled?, true) == true,
      sampler: Keyword.get(opts, :sampler, Brain.Visual.LumaSampler),
      gate: :atomics.new(2, signed: false),
      telemetry_id: "brain-visual-cortex-#{System.unique_integer([:positive])}"
    }

    if state.enabled? do
      :ok = :telemetry.attach(state.telemetry_id, @observation_event,
        &__MODULE__.handle_observation/4, %{pid: self(), gate: state.gate})
    end

    {:ok, state}
  end

  @impl true
  def terminate(_reason, %{telemetry_id: id}) when is_binary(id) do
    :telemetry.detach(id)
    :ok
  end

  def terminate(_, _), do: :ok

  @impl true
  def handle_call(:latest, _from, state), do: {:reply, state.last_features, state}

  def handle_call(:status, _from, state) do
    {:reply,
     %{
       enabled?: state.enabled?,
       count: state.count,
       failure_count: state.failure_count,
       dropped_count: :atomics.get(state.gate, 2),
       last_features: state.last_features,
       last_error: state.last_error,
       last_failure: state.last_failure,
       consecutive_successes: state.consecutive_successes,
       sensory_baseline: Brain.Visual.Baseline.summarize(state.sensory_history)
     }, state}
  end

  @impl true
  def handle_info({:visual_observation, _measurements, observation}, state)
      when is_map(observation) do
    # Only one observation may wait or decode at a time. Release admission
    # before emitting the completed feature event.
    result =
      try do
        if raw_camera_observation?(observation) do
          sample_observation(state.sampler, observation, map_get(observation, :frame_path))
        else
          :ignored
        end
      after
        :atomics.put(state.gate, 1, 0)
      end

    case result do
      {:ok, pixels, method, extra} ->
        {features, state} = extract_features(observation, pixels, state, method, extra)
        Brain.Blackboard.publish(features)

        :telemetry.execute(@features_event,
          %{count: state.count, mean_luminance: features.mean_luminance,
            change_fraction: features.change_fraction || 0.0}, features)

        {:noreply, state}

      {:error, reason} ->
        {:noreply, record_failure(state, reason, map_get(observation, :frame_path))}

      :ignored ->
        {:noreply, state}
    end
  end

  def handle_info(_msg, state), do: {:noreply, state}

  # Match camera provenance before decoding. The private snapshot remains
  # immutable even if latest.jpg is replaced during external processing.
  defp sample_observation(sampler, observation, path) do
    case map_get(observation, :frame_sha256) do
      nil ->
        if sampler == Brain.Visual.OpenCVAdapter,
          do: {:error, :missing_frame_digest},
          else: normalize_sample(safely_sample(sampler, path))

      digest when is_binary(digest) ->
        with {:ok, %File.Stat{size: size}} when size > 0 and size <= 8_388_608 <- File.stat(path),
             {:ok, bytes} when byte_size(bytes) == size <- File.read(path),
             true <- Base.encode16(:crypto.hash(:sha256, bytes), case: :lower) == digest do
          snapshot = path <> ".sample.#{System.unique_integer([:positive, :monotonic])}.jpg"

          case File.write(snapshot, bytes, [:binary, :exclusive]) do
            :ok ->
              try do
                normalize_sample(safely_sample(sampler, snapshot))
              after
                File.rm(snapshot)
              end
            {:error, reason} -> {:error, {:snapshot_write, reason}}
          end
        else
          _ -> {:error, :stale_or_invalid_frame}
        end

      _ ->
        {:error, :invalid_frame_digest}
    end
  end

  defp normalize_sample({:ok, pixels}) when is_binary(pixels) and byte_size(pixels) == @pixel_count,
    do: {:ok, pixels, :grayscale_8x8, %{}}

  defp normalize_sample({:ok, %{grid: pixels, method: method, features: extra}})
       when is_binary(pixels) and byte_size(pixels) == @pixel_count and
              method in [:opencv_v1, :grayscale_8x8] and is_map(extra),
    do: {:ok, pixels, method, extra}

  defp normalize_sample({:ok, _}), do: {:error, :invalid_sample_size}
  defp normalize_sample({:error, reason}), do: {:error, reason}
  defp normalize_sample(_), do: {:error, :invalid_sampler_response}

  defp raw_camera_observation?(observation) do
    map_get(observation, :kind) == :visual_observation and
      map_get(observation, :source) == :camera and
      map_get(observation, :decoder) in [nil, :none] and
      map_get(observation, :decoded?, false) == false and
      is_binary(map_get(observation, :frame_path))
  end

  defp extract_features(observation, pixels, state, method, extra) do
    grid = :binary.bin_to_list(pixels)
    mean = Float.round(Enum.sum(grid) / (@pixel_count * 255), 4)
    change =
      if state.last_method == method, do: frame_change(grid, state.last_grid), else: nil

    features = %{
      kind: :visual_features,
      source: :camera,
      method: method,
      frame_id: map_get(observation, :frame_id),
      frame_sha256: map_get(observation, :frame_sha256),
      sensory_metrics: extra,
      frame_path: map_get(observation, :frame_path),
      observed_at_ms: map_get(observation, :observed_at_ms),
      analyzed_at_ms: System.system_time(:millisecond),
      mean_luminance: mean,
      quadrants: %{
        top_left: quadrant(grid, 0..3, 0..3),
        top_right: quadrant(grid, 0..3, 4..7),
        bottom_left: quadrant(grid, 4..7, 0..3),
        bottom_right: quadrant(grid, 4..7, 4..7)
      },
      change_fraction: change,
      change_basis: if(is_nil(change), do: :first_frame, else: :pixel_difference),
      semantic_status: :uninterpreted,
      description: nil,
      labels: [],
      decoded?: false,
      v: 1
    }

    {features,
     %{state |
       count: state.count + 1,
       last_features: features,
       last_error: nil,
       consecutive_successes: state.consecutive_successes + 1,
       sensory_history: Brain.Visual.Baseline.append(state.sensory_history, features),
       last_method: method,
       last_grid: grid}}
  end

  defp quadrant(grid, rows, cols) do
    values = for row <- rows, col <- cols, do: Enum.at(grid, row * @grid_width + col)
    Float.round(Enum.sum(values) / (length(values) * 255), 4)
  end

  defp frame_change(_grid, nil), do: nil

  defp frame_change(grid, previous) do
    difference =
      Enum.zip(grid, previous)
      |> Enum.reduce(0, fn {current, old}, total -> total + abs(current - old) end)

    Float.round(difference / (@pixel_count * 255), 4)
  end

  defp record_failure(state, reason, path) do
    error = %{
      reason: reason,
      frame_path: path,
      occurred_at_ms: System.system_time(:millisecond)
    }

    :telemetry.execute(@error_event,
      %{count: state.failure_count + 1}, error)

    %{state |
      failure_count: state.failure_count + 1,
      last_error: error,
      last_failure: Map.delete(error, :frame_path),
      consecutive_successes: 0}
  end

  defp safely_sample(sampler, path) do
    cond do
      is_function(sampler, 1) -> sampler.(path)
      is_atom(sampler) -> sampler.sample(path)
      true -> {:error, :invalid_sampler}
    end
  rescue
    _ -> {:error, :sampler_failed}
  catch
    :exit, _ -> {:error, :sampler_exit}
  end

  defp map_get(map, key, default \\ nil) when is_map(map),
    do: Map.get(map, key, Map.get(map, to_string(key), default))

  defp safe_call(server, message) when is_atom(server) do
    case Process.whereis(server) do
      nil -> {:error, :not_started}
      _ -> GenServer.call(server, message, 12_000)
    end
  catch
    :exit, {:noproc, _} -> {:error, :not_started}
    :exit, {:timeout, _} -> {:error, :busy}
  end

  defp safe_call(server, message) when is_pid(server) do
    if Process.alive?(server) do
      GenServer.call(server, message, 12_000)
    else
      {:error, :not_started}
    end
  catch
    :exit, {:noproc, _} -> {:error, :not_started}
    :exit, {:timeout, _} -> {:error, :busy}
  end

  defp normalize_opts(opts) when is_list(opts), do: opts
  defp normalize_opts(opts) when is_map(opts), do: Map.to_list(opts)
  defp normalize_opts(_), do: []
end
