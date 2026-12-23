"""Thin vendor extractor interface and live FRED/ECB clients."""

from riskai_data.extractors.base import Extractor, IngestionRun, RawRecord
from riskai_data.extractors.ecb import (
    EcbAPIError,
    EcbExtractor,
    EcbExtractorError,
    parse_ecb_series_key,
)
from riskai_data.extractors.fred import (
    FredAPIError,
    FredExtractor,
    FredExtractorError,
    MissingFredAPIKeyError,
)

__all__ = [
    "EcbAPIError",
    "EcbExtractor",
    "EcbExtractorError",
    "Extractor",
    "FredAPIError",
    "FredExtractor",
    "FredExtractorError",
    "IngestionRun",
    "MissingFredAPIKeyError",
    "RawRecord",
    "parse_ecb_series_key",
]
