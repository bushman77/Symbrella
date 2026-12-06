defmodule Brain.Experiment.Runner do
  @moduledoc """
  Supervised, browser-independent experiment clock and read-only telemetry
  collector. One shared run, no camera control or cognitive state mutation.
  """
  use GenServer
  alias Brain.Experiment.{Protocol, Report}

  @event [:brain, :visual, :features]
  @max_samples 300
  @max_pauses 30

  def start_link(opts \\ []) do
    name = Keyword.get(opts, :name, __MODULE__)
    if name, do: GenServer.start_link(__MODULE__, opts, name: name),
      else: GenServer.start_link(__MODULE__, opts)
  end

  def status(server \\ __MODULE__), do: call(server, :status)
  def start(id, server \\ __MODULE__), do: call(server, {:start, id})
  def pause(server \\ __MODULE__), do: call(server, :pause)
  def resume(server \\ __MODULE__), do: call(server, :resume)
  def abort(server \\ __MODULE__), do: call(server, :abort)

  defp call(server, msg) do
    GenServer.call(server, msg, 1_000)
  catch
    :exit, _ -> {:error, :unavailable}
  end

  @impl true
  def init(_opts) do
    id = "brain-experiment-#{System.unique_integer([:positive, :monotonic])}"
    :ok = :telemetry.attach(id, @event, &__MODULE__.observe/4, self())
    {:ok, %{handler: id, run: nil, token: nil}}
  end

  @impl true
  def terminate(_, state), do: :telemetry.detach(state.handler)

  @doc false
  def observe(_event, _measurements, metadata, pid) do
    case Report.project(metadata) do
      nil -> :ok
      row -> send(pid, {:experiment_sample, row})
    end
    :ok
  end

  @impl true
  def handle_call(:status, _, state), do: {:reply, snapshot(state.run), state}

  def handle_call({:start, id}, _, state) do
    if active?(state.run) do
      {:reply, {:error, :already_running}, state}
    else
      case Protocol.fetch(id) do
        {:ok, protocol} ->
          run = %{id: System.unique_integer([:positive, :monotonic]),
            protocol: protocol, index: 0, stage: :preparing, paused_stage: nil,
            deadline: nil, remaining_ms: 0, started_at_ms: utc_now(),
            ended_at_ms: nil, windows: [], samples: [], overflow: 0, pauses: 0}
          next = arm(%{state | run: run}, phase(run).preparation_ms)
          {:reply, :ok, next}
        error -> {:reply, error, state}
      end
    end
  end

  def handle_call(:pause, _, %{run: %{stage: stage} = run} = state)
      when stage in [:preparing, :measuring] do
    if run.pauses >= @max_pauses do
      {:reply, {:error, :pause_limit}, state}
    else
      remaining = max(run.deadline - mono_now(), 0)
      run = close_window(run, utc_now())
      next = %{run | stage: :paused, paused_stage: stage, remaining_ms: remaining,
        deadline: nil, pauses: run.pauses + 1}
      {:reply, :ok, %{state | run: next, token: nil}}
    end
  end

  def handle_call(:resume, _, %{run: %{stage: :paused} = run} = state) do
    run = %{run | stage: run.paused_stage, paused_stage: nil}
    run = if run.stage == :measuring, do: open_window(run), else: run
    {:reply, :ok, arm(%{state | run: run}, run.remaining_ms)}
  end

  def handle_call(:abort, _, state) do
    if active?(state.run) do
      {:reply, :ok, finish(state, :aborted)}
    else
      {:reply, {:error, :not_running}, state}
    end
  end

  def handle_call(_, _, state), do: {:reply, {:error, :invalid_transition}, state}

  @impl true
  def handle_info({:advance, token}, %{token: token, run: run} = state)
      when not is_nil(token) do
    next =
      case run.stage do
        :preparing ->
          run = open_window(%{run | stage: :measuring})
          arm(%{state | run: run}, phase(run).duration_ms)
        :measuring ->
          run = close_window(run, utc_now())
          if run.index + 1 < length(run.protocol.phases) do
            run = %{run | index: run.index + 1, stage: :preparing}
            arm(%{state | run: run}, phase(run).preparation_ms)
          else
            finish(%{state | run: run}, :completed)
          end
      end
    {:noreply, next}
  end

  def handle_info({:experiment_sample, row}, %{run: run} = state) when is_map(run) do
    # Late completions may still belong to a closed observation interval.
    # Attribute by observation time, not the time the collector receives it.
    id = Report.phase_for(run.windows, row.observed_at_ms)
    duplicate = Enum.any?(run.samples, &(&1.frame_id == row.frame_id and
      &1.observed_at_ms == row.observed_at_ms))
    run =
      cond do
        is_nil(id) or duplicate -> run
        length(run.samples) >= @max_samples -> %{run | overflow: run.overflow + 1}
        true -> %{run | samples: [Map.put(row, :phase, id) | run.samples]}
      end
    {:noreply, %{state | run: run}}
  end

  def handle_info(_, state), do: {:noreply, state}

  defp active?(%{stage: stage}), do: stage in [:preparing, :measuring, :paused]
  defp active?(_), do: false
  defp phase(run), do: Enum.at(run.protocol.phases, run.index)
  defp mono_now, do: System.monotonic_time(:millisecond)
  defp utc_now, do: System.system_time(:millisecond)

  defp arm(state, ms) do
    token = make_ref()
    Process.send_after(self(), {:advance, token}, ms)
    %{state | token: token, run: %{state.run | deadline: mono_now() + ms}}
  end

  defp open_window(run) do
    window = %{phase: phase(run).id, start_ms: utc_now(), end_ms: nil}
    %{run | windows: [window | run.windows]}
  end

  defp close_window(%{windows: [%{end_ms: nil} = first | rest]} = run, time),
    do: %{run | windows: [%{first | end_ms: time} | rest]}
  defp close_window(run, _), do: run

  defp finish(state, stage) do
    time = utc_now()
    run = close_window(state.run, time)
    %{state | token: nil,
      run: %{run | stage: stage, deadline: nil, remaining_ms: 0, ended_at_ms: time}}
  end

  defp snapshot(nil), do: %{stage: :idle}
  defp snapshot(run) do
    remaining =
      if is_integer(run.deadline), do: max(run.deadline - mono_now(), 0),
        else: run.remaining_ms
    samples = Enum.reverse(run.samples)
    run
    |> Map.drop([:deadline, :paused_stage])
    |> Map.merge(%{remaining_ms: remaining, phase: phase(run),
      samples: samples, windows: Enum.reverse(run.windows),
      summaries: Report.summaries(run.protocol.phases, samples)})
  end
end
