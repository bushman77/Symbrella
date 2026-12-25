# P-201 — Tokenizer defaults (dev): words-only, no char-grams
import Config
config :brain, :ml_enabled, false

config :symbrella_web, SymbrellaWeb.Endpoint,
  server: true,
  http: [ip: {0, 0, 0, 0}, port: 4000],
  url: [host: "localhost", port: 4000],
  code_reloader: true,
  debug_errors: true,
  check_origin: false,
  # Development cookies must not be forgeable with a secret committed to Git.
  # A fresh key is created each startup unless explicitly configured.
  secret_key_base:
    System.get_env("SYMBRELLA_DEV_SECRET_KEY_BASE") ||
      Base.encode64(:crypto.strong_rand_bytes(64)),
  live_reload: [
    patterns: [
      ~r"priv/static/.*(js|css|png|jpeg|jpg|gif|svg)$",
      ~r"lib/symbrella_web/(controllers|live|components)/.*(ex|heex)$",
      ~r"priv/gettext/.*(po)$"
    ]
  ]

# Dev-only routes (LiveDashboard/mailbox)
config :symbrella_web, :dev_routes, true

# Dev ergonomics
config :logger, :console, format: "[$level] $message\n"
config :phoenix, :plug_init_mode, :runtime

config :phoenix_live_view,
  debug_heex_annotations: true,
  debug_attributes: true,
  enable_expensive_runtime_checks: true

# Disable Swoosh API client in dev
config :swoosh, :api_client, false

# Helpful stacktraces in dev
config :phoenix, :stacktrace_depth, 20

# ---- Core tokenizer defaults (dev) -----------------------------------
config :core, :tokenizer_defaults,
  mode: :words,
  emit_chargrams: false

config :core, :log_llm_prompts?, false

# Local development only: show bounded first/revision LLM drafts in Explain.
# This stores previews in chat history; production defaults to false.
config :core, :expose_llm_drafts_in_explain?, true

config :brain, Brain.CycleClock, hz: 20

# Configure DroidCam using either an environment override or the private,
# git-ignored umbrella-root priv/droidcam_url file (one URL per file).
# No address is committed to the repository. The cortex runs without a
# camera; the camera and bridge start only after a URL is configured.
local_camera_url_file = Path.expand("../priv/droidcam_url", __DIR__)

camera_url =
  case System.get_env("SYMBRELLA_CAMERA_URL") do
    nil ->
      case File.read(local_camera_url_file) do
        {:ok, url} -> String.trim(url)
        {:error, _} -> ""
      end

    url ->
      String.trim(url)
  end

config :brain, Brain.Camera,
  enabled?: camera_url != "",
  preview?: camera_url != "" and System.get_env("SYMBRELLA_CAMERA_PREVIEW") in ["1", "true", "yes"],
  ffmpeg: "ffmpeg",
  source: {:mjpeg_url, camera_url},
  input_format: "mjpeg",
  video_size: "640x480",
  interval_ms: 10_000,
  output_path: "priv/latest.jpg",
  timeout_ms: 11_000,
  loglevel: "warning"

# OpenCV is opt-in; existing FFmpeg sampler remains the default.
config :brain, Brain.Visual.Cortex,
  sampler:
    if(System.get_env("SYMBRELLA_VISION_OPENCV") in ["1", "true", "yes"],
      do: Brain.Visual.OpenCVAdapter,
      else: Brain.Visual.LumaSampler
    )

config :brain, Brain.MoodCore,
  clock: :cycle,
  half_life_ms: %{da: 30_000, "5ht": 60_000, glu: 90_000, ne: 45_000},
  init: %{da: 0.35, "5ht": 0.50, glu: 0.40, ne: 0.50}

# config/dev.exs (and prod.exs)
config :brain, Brain.MoodPolicy,
  # overall strength (try 0.5..1.5)
  gain: 1.0,
  # rate-limit bumps from rapid-fire intents
  min_interval_ms: 150

# Optional extra LIFG outer weights in dev (kept from your original)
config :brain, :lifg_weights, prime: 0.05

# LIFG Stage1 confidence calibration (experimental; off in test/prod).
# Without these, same-POS Wiktionary senses tie exactly when context is
# silent and top_p is ~1/slate_size. See Brain.LIFG.Stage1.sense_rank_factor/2
# and apply_softmax_temperature/1. Set decay to 0.0 / temperature to 1.0 to
# restore the old behaviour.
# Disabled 2026-11-19 (COLLAB §16.5): with these on, 8 Brain LIFG tests fail
# (context loses to sense rank, reanalysis alt_ids vanish, fabricated
# confidence on genuinely ambiguous senses). Kept as opt-in knobs only.
config :brain, :lifg_sense_rank_decay, 0.0
config :brain, :lifg_softmax_temperature, 1.0
