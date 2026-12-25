defmodule Brain.Visual.OpenCVAdapter do
  @moduledoc """
  Optional CPU-only OpenCV sampler; external Python process, bounded input
  and fixed-size binary output. No semantic interpretation or memory writes.
  """
  @scale 1_000_000
  @max_pixels 4_194_304

  def sample(path) when is_binary(path) do
    case run(path) do
      {:ok, _} = result -> result
      {:error, reason} ->
        case Brain.Visual.LumaSampler.sample(path) do
          {:ok, grid} ->
            {:ok, %{grid: grid, method: :grayscale_8x8,
                    features: %{fallback_reason: reason}}}
          {:error, fallback} ->
            {:error, {:opencv_and_fallback_failed, reason, fallback}}
        end
    end
  end

  def sample(_), do: {:error, :invalid_frame_path}

  defp run(path) do
    with python when is_binary(python) <- System.find_executable("python3"),
         timeout when is_binary(timeout) <- System.find_executable("timeout"),
         priv when is_list(priv) <- :code.priv_dir(:brain),
         script <- Path.join(List.to_string(priv), "opencv_features.py"),
         true <- File.regular?(script) do
      case System.cmd(timeout, ["-k", "1s", "4s", python, script, path]) do
        {record, 0} -> decode(record)
        {_, status} when status in [124, 137] -> {:error, :opencv_timeout}
        {_, status} -> {:error, {:opencv_exit, status}}
      end
    else
      _ -> {:error, :opencv_runtime_unavailable}
    end
  rescue
    _ -> {:error, :opencv_process_failed}
  end

  @doc false
  def decode(<<"CV01", width::unsigned-big-32, height::unsigned-big-32,
               grid::binary-size(64), rest::binary-size(72)>>)
      when width > 0 and height > 0 and width * height <= @max_pixels do
    values = for <<value::unsigned-big-32 <- rest>>, do: value

    if Enum.all?(values, &(&1 <= @scale)) do
      [contrast, edges, saturation, red, green, blue | hue] = values

      {:ok, %{grid: grid, method: :opencv_v1,
        features: %{
          actual_width: width, actual_height: height,
          contrast: contrast / @scale, edge_density: edges / @scale,
          mean_saturation: saturation / @scale,
          mean_rgb: %{red: red / @scale, green: green / @scale, blue: blue / @scale},
          hue_histogram: Enum.map(hue, &(&1 / @scale)),
          hue_basis: :saturated_pixels_fraction_of_frame
        }}}
    else
      {:error, :invalid_opencv_metric}
    end
  end

  def decode(_), do: {:error, :invalid_opencv_record}
end
