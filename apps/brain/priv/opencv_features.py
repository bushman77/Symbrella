"""P-062 bounded nonsemantic image features; binary stdout only."""
import os
import struct
import sys

os.environ["OPENCV_IO_MAX_IMAGE_PIXELS"] = "4194304"
os.environ["OPENCV_IO_MAX_IMAGE_WIDTH"] = "4096"
os.environ["OPENCV_IO_MAX_IMAGE_HEIGHT"] = "4096"

def record(path):
    import cv2
    import numpy as np
    cv2.setNumThreads(1)

    with open(path, "rb") as source:
        raw = source.read(8_388_609)
    if not 0 < len(raw) <= 8_388_608:
        raise ValueError("invalid encoded size")
    image = cv2.imdecode(np.frombuffer(raw, dtype=np.uint8),
                         cv2.IMREAD_COLOR | cv2.IMREAD_IGNORE_ORIENTATION)
    if image is None:
        raise ValueError("invalid image")
    height, width = image.shape[:2]
    if width * height > 4_194_304:
        raise ValueError("invalid dimensions")
    factor = min(1.0, 320 / max(width, height))
    small = cv2.resize(image, (max(1, round(width * factor)),
                               max(1, round(height * factor))),
                       interpolation=cv2.INTER_AREA)
    gray = cv2.cvtColor(small, cv2.COLOR_BGR2GRAY)
    grid = cv2.resize(gray, (8, 8), interpolation=cv2.INTER_AREA).tobytes()
    h, s, v = cv2.split(cv2.cvtColor(small, cv2.COLOR_BGR2HSV))
    valid = (s >= 48) & (v >= 32)
    hist = np.bincount(h[valid] // 15, minlength=12) / h.size
    blue, green, red = small.mean(axis=(0, 1)) / 255.0
    metrics = [gray.std() / 127.5,
               np.count_nonzero(cv2.Canny(gray, 60, 120)) / gray.size,
               s.mean() / 255.0, red, green, blue, *hist]
    scaled = [round(min(1.0, max(0.0, float(x))) * 1_000_000) for x in metrics]
    return struct.pack(">4sII64s18I", b"CV01", width, height, grid, *scaled)

if __name__ == "__main__":
    try:
        sys.stdout.buffer.write(record(sys.argv[1]))
    except Exception:
        sys.exit(2)
