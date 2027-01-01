"""Validate raster attachments from their bytes, not their filenames."""

import os
import stat
import warnings
from io import BytesIO
from pathlib import Path
from typing import Any

from PIL import Image

MAX_IMAGE_BYTES = 20 * 1024 * 1024
IMAGE_TYPES = {
    "PNG": "image/png",
    "JPEG": "image/jpeg",
    "GIF": "image/gif",
    "WEBP": "image/webp",
}


def without_image_result(data: dict[str, Any]) -> dict[str, Any]:
    """Avoid duplicating a saved image as base64 in events and history."""
    item = data.get("item")
    if isinstance(item, dict) and item.get("type") == "imageGeneration":
        path = item.get("savedPath")
        if isinstance(path, str) and Path(path).is_absolute() and "result" in item:
            return {**data, "item": {k: v for k, v in item.items() if k != "result"}}
    return data


def message_image_paths(data: dict[str, object]) -> list[object]:
    """Expose viewed and generated images as attachments, including historical events."""
    attachments = data.get("attachments")
    paths = list(attachments) if isinstance(attachments, list) else []
    item = data.get("item")
    if isinstance(item, dict) and item.get("type") in ("imageView", "imageGeneration"):
        path = item.get("savedPath" if item["type"] == "imageGeneration" else "path")
        if isinstance(path, str) and Path(path).is_absolute() and path not in paths:
            paths.append(path)
    return paths


def image_type(content: bytes) -> str:
    if not content or len(content) > MAX_IMAGE_BYTES:
        raise ValueError("attachment must be between 1 byte and 20 MiB")
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("error", Image.DecompressionBombWarning)
            with Image.open(BytesIO(content), formats=list(IMAGE_TYPES)) as image:
                media_type = IMAGE_TYPES[image.format]
                image.verify()
            # Some formats only discover truncated pixel data during decoding.
            with Image.open(BytesIO(content), formats=list(IMAGE_TYPES)) as image:
                image.load()
    except (
        OSError,
        ValueError,
        SyntaxError,
        Image.DecompressionBombError,
        Image.DecompressionBombWarning,
    ) as error:
        raise ValueError(
            "attachment must be a valid PNG, JPEG, GIF or WebP image"
        ) from error
    return media_type


def read_image(path: Path) -> tuple[bytes, str]:
    # Check the opened file, not a racy pathname stat; never block on a FIFO.
    with os.fdopen(os.open(path, os.O_RDONLY | os.O_NONBLOCK), "rb") as stream:
        if not stat.S_ISREG(os.fstat(stream.fileno()).st_mode):
            raise OSError("attachment is not a regular file")
        content = stream.read(MAX_IMAGE_BYTES + 1)
    return content, image_type(content)
