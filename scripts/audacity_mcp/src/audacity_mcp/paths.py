"""Filesystem boundaries for paths passed to Audacity."""

from __future__ import annotations

import os
from pathlib import Path


class PathPolicy:
    def __init__(self, roots: list[Path]) -> None:
        if not roots:
            raise ValueError("At least one allowed file directory must be configured")
        self.roots = tuple(root.expanduser().resolve() for root in roots)

    @classmethod
    def from_environment(cls) -> "PathPolicy":
        configured = os.environ.get("AUDACITY_MCP_ALLOWED_PATHS")
        if configured:
            roots = [Path(item) for item in configured.split(os.pathsep) if item]
        else:
            roots = [Path.home()]
        return cls(roots)

    def resolve(self, filename: str, *, must_exist: bool) -> Path:
        if not filename or "\0" in filename:
            raise ValueError("A non-empty file path is required")
        path = Path(filename).expanduser().resolve(strict=must_exist)
        if not any(path == root or root in path.parents for root in self.roots):
            roots = ", ".join(str(root) for root in self.roots)
            raise ValueError(f"Path is outside the configured allowed directories: {roots}")
        if must_exist and not path.is_file():
            raise ValueError(f"Input path is not a regular file: {path}")
        if not must_exist:
            if not path.parent.is_dir():
                raise ValueError(f"Output directory does not exist: {path.parent}")
            if path.exists() and not path.is_file():
                raise ValueError(f"Output path is not a regular file: {path}")
        return path