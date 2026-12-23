"""Thin vendor extractor interface. Concrete FRED/ECB/Databento clients land in follow-on work."""

from riskai_data.extractors.base import Extractor, IngestionRun, RawRecord

__all__ = ["Extractor", "IngestionRun", "RawRecord"]
