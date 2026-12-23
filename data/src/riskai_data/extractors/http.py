"""Small stdlib HTTP helper shared by vendor extractors.

Production uses ``urllib.request`` with retries for transient failures. Tests
can inject either a requests-like ``http_client`` (object with ``.get``) or a
``fetcher`` callable instead of performing live HTTP.
"""

from __future__ import annotations

import inspect
import json
import time
import urllib.request
from collections.abc import Callable, Mapping
from typing import Any
from urllib.error import HTTPError, URLError
from urllib.parse import urlencode

DEFAULT_USER_AGENT = "riskai-data/0.1"
RETRYABLE_STATUS_CODES = {408, 425, 429, 500, 502, 503, 504}


class HttpTransportError(RuntimeError):
    """Raised when an HTTP request fails after retries."""

    def __init__(self, message: str, *, status_code: int | None = None) -> None:
        super().__init__(message)
        self.status_code = status_code


class HttpTransport:
    """GET bytes with optional injected client/fetcher and bounded retries."""

    def __init__(
        self,
        *,
        timeout: float = 30.0,
        max_retries: int = 3,
        backoff_seconds: float = 0.5,
        http_client: Any | None = None,
        fetcher: Callable[..., Any] | None = None,
    ) -> None:
        if max_retries < 0:
            raise ValueError("max_retries must be >= 0")
        self.timeout = timeout
        self.max_retries = max_retries
        self.backoff_seconds = backoff_seconds
        self.http_client = http_client
        self.fetcher = fetcher

    def get(
        self,
        url: str,
        params: Mapping[str, str] | None = None,
        headers: Mapping[str, str] | None = None,
    ) -> bytes:
        query = {key: str(value) for key, value in (params or {}).items() if value is not None}
        request_headers = {"User-Agent": DEFAULT_USER_AGENT, **(headers or {})}
        attempts = self.max_retries + 1
        last_error: HttpTransportError | None = None
        for attempt in range(attempts):
            try:
                return self._get_once(url, query, request_headers)
            except HttpTransportError as exc:
                last_error = exc
                if not _is_retryable(exc) or attempt == attempts - 1:
                    raise
                if self.backoff_seconds > 0:
                    time.sleep(self.backoff_seconds * (2**attempt))
        if last_error is not None:  # pragma: no cover - defensive
            raise last_error
        raise HttpTransportError(f"request failed for {url}")  # pragma: no cover

    def _get_once(
        self, url: str, params: dict[str, str], headers: dict[str, str]
    ) -> bytes:
        if self.fetcher is not None:
            try:
                return _normalize_body(_call_fetcher(self.fetcher, url, params, headers))
            except HttpTransportError:
                raise
            except Exception as exc:
                raise HttpTransportError(f"request fetcher failed for {url}: {exc}") from exc
        if self.http_client is not None:
            return _response_body(self.http_client, url, params, headers, self.timeout)
        return _urllib_get(url, params, headers, self.timeout)


def _is_retryable(exc: HttpTransportError) -> bool:
    if exc.status_code is None:
        return True
    return exc.status_code in RETRYABLE_STATUS_CODES


def _normalize_body(result: Any) -> bytes:
    if isinstance(result, bytes):
        return result
    if isinstance(result, str):
        return result.encode("utf-8")
    if isinstance(result, (Mapping, list)):
        return json.dumps(result).encode("utf-8")
    raise HttpTransportError(f"unsupported fetcher result type: {type(result).__name__}")


def _call_fetcher(
    fetcher: Callable[..., Any],
    url: str,
    params: dict[str, str],
    headers: dict[str, str],
) -> Any:
    try:
        signature = inspect.signature(fetcher)
    except (TypeError, ValueError):
        return fetcher(url, params=params, headers=headers)

    parameters = list(signature.parameters.values())
    has_var_kw = any(p.kind is inspect.Parameter.VAR_KEYWORD for p in parameters)
    has_var_pos = any(p.kind is inspect.Parameter.VAR_POSITIONAL for p in parameters)
    names = {p.name for p in parameters}
    positional = [
        p
        for p in parameters
        if p.kind in (inspect.Parameter.POSITIONAL_ONLY, inspect.Parameter.POSITIONAL_OR_KEYWORD)
    ]

    kwargs: dict[str, Any] = {}
    if "params" in names or has_var_kw:
        kwargs["params"] = params
    if "headers" in names or has_var_kw:
        kwargs["headers"] = headers

    if not positional:
        if has_var_pos:
            return fetcher(url, params, headers)
        if has_var_kw:
            return fetcher(url=url, **kwargs)
        return fetcher()

    if positional[0].name in kwargs:
        # Callable starts with a `params`/`headers` parameter; no URL slot.
        return fetcher(**kwargs)

    args: list[Any] = [url]
    extra = [p for p in positional[1:] if p.name not in kwargs]
    if extra:
        values = [params, headers]
        args.extend(values[: len(extra)])
        return fetcher(*args)
    return fetcher(*args, **kwargs)


def _response_body(
    client: Any,
    url: str,
    params: dict[str, str],
    headers: dict[str, str],
    timeout: float,
) -> bytes:
    get = client.get
    kwargs: dict[str, Any] = {"params": params}
    try:
        signature = inspect.signature(get)
    except (TypeError, ValueError):
        kwargs["headers"] = headers
        kwargs["timeout"] = timeout
    else:
        names = set(signature.parameters)
        has_var_kw = any(
            p.kind is inspect.Parameter.VAR_KEYWORD
            for p in signature.parameters.values()
        )
        if "headers" in names or has_var_kw:
            kwargs["headers"] = headers
        if "timeout" in names or has_var_kw:
            kwargs["timeout"] = timeout
    try:
        response = get(url, **kwargs)
    except HttpTransportError:
        raise
    except Exception as exc:
        raise HttpTransportError(f"HTTP client failed for {url}: {exc}") from exc

    status = getattr(response, "status_code", None)
    if status is None:
        status = getattr(response, "status", None)
    if isinstance(status, int) and status >= 400:
        body = _response_text(response)
        raise HttpTransportError(
            f"HTTP {status} for {url}: {body[:300]}", status_code=status
        )
    raise_for_status = getattr(response, "raise_for_status", None)
    if callable(raise_for_status):
        try:
            raise_for_status()
        except Exception as exc:
            status_code = getattr(getattr(exc, "response", None), "status_code", None)
            if not isinstance(status_code, int):
                status_code = status if isinstance(status, int) else None
            raise HttpTransportError(
                f"HTTP error for {url}: {exc}", status_code=status_code
            ) from exc

    content = getattr(response, "content", None)
    if isinstance(content, (bytes, bytearray)):
        return bytes(content)
    if isinstance(content, str):
        return content.encode("utf-8")
    text = getattr(response, "text", None)
    if isinstance(text, str):
        return text.encode("utf-8")
    if isinstance(response, (bytes, bytearray, str, Mapping, list)):
        return _normalize_body(response)
    raise HttpTransportError(f"unsupported HTTP client response type: {type(response).__name__}")


def _response_text(response: Any) -> str:
    content = getattr(response, "content", None)
    if isinstance(content, (bytes, bytearray)):
        return bytes(content).decode("utf-8", errors="replace")
    text = getattr(response, "text", None)
    if isinstance(text, str):
        return text
    return ""


def _urllib_get(
    url: str,
    params: dict[str, str],
    headers: dict[str, str],
    timeout: float,
) -> bytes:
    full_url = f"{url}?{urlencode(params)}" if params else url
    request = urllib.request.Request(full_url, headers=headers, method="GET")
    try:
        with urllib.request.urlopen(  # noqa: S310 - https vendor URLs
            request, timeout=timeout
        ) as response:
            return response.read()
    except HTTPError as exc:
        body = exc.read().decode("utf-8", errors="replace")
        raise HttpTransportError(
            f"HTTP {exc.code} for {url}: {body[:300]}", status_code=exc.code
        ) from exc
    except (URLError, TimeoutError, OSError) as exc:
        raise HttpTransportError(f"request failed for {url}: {exc}") from exc
