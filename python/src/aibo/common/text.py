"""Normalize protocol text for PostgreSQL's NUL-free text representation."""

from typing import Any


def visible_nuls(value: Any) -> Any:
    """Show actual NULs as ␀, leaving literal backslash escapes unchanged."""
    if isinstance(value, str):
        return value.replace("\x00", "␀")
    if isinstance(value, dict):
        return {visible_nuls(key): visible_nuls(item) for key, item in value.items()}
    if isinstance(value, list):
        return [visible_nuls(item) for item in value]
    return value
