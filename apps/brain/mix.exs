defmodule Brain.MixProject do
  use Mix.Project

  def project do
    [
      app: :brain,
      version: "0.1.0",
      build_path: "../../_build",
      config_path: "../../config/config.exs",
      deps_path: "../../deps",
      lockfile: "../../mix.lock",
      elixirc_paths: elixirc_paths(Mix.env()),
      start_permanent: Mix.env() == :prod,
      deps: deps()
    ]
  end

  def application do
    [
      extra_applications: [:logger, :crypto]
      # note: no :mod here; Symbrella supervises Brain
    ]
  end

  defp elixirc_paths(:test), do: ["lib", "test/support"]
  defp elixirc_paths(_), do: ["lib"]

  defp deps do
    [
      {:phoenix_pubsub, "~> 2.1"},
      {:stream_data, "~> 1.2", only: :test, override: true},
      {:benchee, "~> 1.4", only: [:dev, :test], runtime: false},
      {:benchee_markdown, "~> 0.3", only: [:dev, :test], runtime: false},
      {:nx, "~> 0.9"},
      {:axon, "~> 0.8"},
      {:db, in_umbrella: true}
    ]
  end
end
