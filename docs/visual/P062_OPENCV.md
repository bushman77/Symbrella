# P-062 — Optional OpenCV primary sensory processing

Status: implemented; Elixir and live camera validation pending.

Existing Brain.Camera -> ObservationBridge -> Cortex -> Blackboard path.
Camera stages captures and atomically renames completed JPEGs; IDs and
SHA-256 identify the bytes. Cortex rejects stale frames, copies matching
bytes to a short-lived snapshot, and admits only one observation while busy.
Legacy path-only samplers remain supported; OpenCV requires frame digests.

Opt in from the umbrella root (Python 3, cv2, numpy, FFmpeg, GNU timeout):
```sh
python3 -c 'import cv2, numpy; print(cv2.__version__)'
SYMBRELLA_VISION_OPENCV=1 mix phx.server
```
Set existing SYMBRELLA_CAMERA_URL or ignored priv/droidcam_url locally.
Stop other DroidCam clients first. Never commit the URL or frames.
Acquisition still uses periodic FFmpeg capture, not a continuous stream.
The Python worker is isolated, CPU-only, bounded by timeout and image size;
analysis uses a maximum 320-pixel side. Existing FFmpeg luminance sampler
is fallback on the same verified snapshot.

Inspect Brain.Visual.Cortex.status/0 and latest/0: method, frame_id,
digest, actual decoded dimensions (OpenCV only), normalized contrast,
edge density, mean RGB, mean saturation, twelve hue bins (fraction of all
sampled pixels with saturation >= 48 and value >= 32), grayscale quadrants,
change fraction, fallback reason and dropped_count. Hue bins are not labels.
Edge density depends on fixed Canny thresholds and resize. Change is mean
absolute grayscale difference, not motion proof. First sample after a backend
change has no comparison. Legacy JPEG-size novelty is not motion evidence.

No object identity, spatial inference, curiosity, WM, episodic persistence,
LLM changes or new Mix dependencies. No Evision yet. Temporary files are
removed on normal completion/error; an abrupt host crash can leave orphans
in ignored priv. Configured camera dimensions are explicitly marked as such.

Validation at umbrella root:
```sh
mix compile
mix test apps/brain/test/brain/visual_cortex_test.exs apps/brain/test/brain/camera_observation_bridge_test.exs apps/brain/test/brain/visual/opencv_adapter_test.exs apps/brain/test/brain/visual/frame_integrity_test.exs
mix test
```
Then opt in and compare real static/changed scenes, confirm :opencv_v1
rather than fallback, and test camera disconnect/recovery. Roll back by
disabling OpenCV or reverting P-062.
