"""Dagster entry point (`[tool.dagster] module_name`). Re-exports `defs`."""

from riskai_data.defs import defs

__all__ = ["defs"]
