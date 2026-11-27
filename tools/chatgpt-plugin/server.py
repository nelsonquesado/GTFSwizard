"""ChatGPT MCP tools backed by the GTFSwizard R package."""

import json
import subprocess
from datetime import date
from pathlib import Path
from tempfile import TemporaryDirectory
from threading import BoundedSemaphore
from typing import Annotated, Literal

from mcp.server.fastmcp import FastMCP
from mcp.types import CallToolResult, TextContent, ToolAnnotations
from pydantic import BaseModel, ConfigDict, Field

from feeds import download_feed

ROOT = Path(__file__).resolve().parent
WORKERS = BoundedSemaphore(2)
MAX_RESULT = 256 * 1024
READ_ONLY = ToolAnnotations(
    readOnlyHint=True, destructiveHint=False, idempotentHint=True, openWorldHint=False
)
mcp = FastMCP("GTFSwizard", host="0.0.0.0", stateless_http=True, json_response=True)

METRICS = {
    "headways": ("by_route", "by_hour", "by_stop", "by_trip", "by_shape", "detailed"),
    "frequency": ("by_route", "by_stop", "by_trip", "by_shape", "detailed"),
    "duration": ("by_route", "by_trip", "detailed"),
    "distance": ("by_route", "by_trip", "detailed"),
    "speed": ("by_route", "by_trip", "detailed"),
    "dwell": ("by_route", "by_hour", "by_trip", "detailed"),
    "fleet": ("by_route", "by_hour", "peak", "detailed"),
    "first_departures": ("default",),
}
Metric = Literal["headways", "frequency", "duration", "distance", "speed", "dwell",
                 "fleet", "first_departures"]
Method = Literal["by_route", "by_hour", "by_stop", "by_trip", "by_shape",
                 "detailed", "peak", "default"]
Distance = Literal["shapes", "straight"]
Limit = Annotated[int, Field(ge=1, le=200)]
Offset = Annotated[int, Field(ge=0, le=2_000_000)]
RouteID = Annotated[str, Field(min_length=1, max_length=150)]


class Attachment(BaseModel):
    model_config = ConfigDict(extra="forbid")
    download_url: str = Field(max_length=8192)
    file_id: str = Field(min_length=1, max_length=256)
    mime_type: str | None = None
    file_name: str | None = None


def result(payload):
    if "error" in payload:
        return CallToolResult(
            isError=True, content=[TextContent(type="text", text=payload["error"])]
        )
    return CallToolResult(structuredContent=payload, content=[
        TextContent(type="text", text=json.dumps(payload, ensure_ascii=False))
    ])


def run_analysis(files, *, sample=False, **options):
    if not WORKERS.acquire(blocking=False):
        return result({"error": "The analysis service is busy. Try again shortly."})
    try:
        with TemporaryDirectory(prefix="gtfswizard-") as temp:
            folder = Path(temp)
            inputs = []
            for index, file in enumerate(files):
                path = folder / f"feed-{index}.zip"
                download_feed(file.download_url, path)
                inputs.append(str(path))
            request = folder / "request.json"
            output = folder / "result.json"
            request.write_text(json.dumps({"sample": sample, **options}), encoding="utf-8")
            process = subprocess.run(
                ["Rscript", "--vanilla", str(ROOT / "analysis.R"), str(request), str(output), *inputs],
                cwd=folder, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                timeout=60, check=False,
            )
            if process.returncode or not output.is_file():
                return result({"error": "The analysis worker could not complete the request."})
            if output.stat().st_size > MAX_RESULT:
                return result({"error": "The table exceeds the response size limit. Use a smaller page."})
            return result(json.loads(output.read_text(encoding="utf-8")))
    except subprocess.TimeoutExpired:
        return result({"error": "The analysis timed out. Try a smaller feed or select a route."})
    except ValueError as error:
        return result({"error": str(error)})
    except OSError:
        return result({"error": "The analysis worker is temporarily unavailable."})
    finally:
        WORKERS.release()


@mcp.tool(annotations=READ_ONLY, meta={"openai/fileParams": ["feed"]})
def inspect_gtfs(
    feed: Attachment,
    table: Literal["routes", "dates", "service_patterns"] = "routes",
    limit: Limit = 50, offset: Offset = 0,
) -> CallToolResult:
    """Inspect an attached GTFS ZIP. List route IDs, active dates, or service patterns before analysis."""
    return run_analysis([feed], operation="inspect", table=table, limit=limit, offset=offset)


@mcp.tool(annotations=READ_ONLY, meta={"openai/fileParams": ["feed"]})
def analyze_gtfs(
    feed: Attachment, service_date: date, metric: Metric, method: Method | None = None,
    route_ids: Annotated[list[RouteID], Field(max_length=50)] | None = None,
    direction_id: Literal[0, 1] | None = None, distance_method: Distance = "shapes",
    limit: Limit = 50, offset: Offset = 0,
) -> CallToolResult:
    """Calculate one metric for a specific GTFS service date, optionally for selected route IDs and direction."""
    return analyze([feed], False, service_date, metric, method, route_ids, direction_id,
                   distance_method, limit, offset)


@mcp.tool(annotations=READ_ONLY, meta={"openai/fileParams": ["baseline", "scenario"]})
def compare_gtfs(
    baseline: Attachment, scenario: Attachment, service_date: date,
    by: Literal["route", "network"] = "route", distance_method: Distance = "shapes",
    limit: Limit = 50, offset: Offset = 0,
) -> CallToolResult:
    """Compare two attached GTFS ZIPs on the same active service date using GTFSwizard's scenario metrics."""
    return run_analysis([baseline, scenario], operation="compare", date=service_date.isoformat(),
                        by=by, distance_method=distance_method, offset=offset, limit=limit)


@mcp.tool(annotations=READ_ONLY)
def explore_fortaleza_example(
    metric: Metric | None = None, service_date: date | None = None,
    method: Method | None = None,
    table: Literal["routes", "dates", "service_patterns"] = "dates",
    limit: Limit = 50, offset: Offset = 0,
) -> CallToolResult:
    """Explore the historical Fortaleza rail feed included with GTFSwizard. Omit metric to inspect its dates or routes."""
    if metric is None:
        return run_analysis([], sample=True, operation="inspect", table=table, limit=limit, offset=offset)
    if service_date is None:
        return result({"error": "Select an active service date from the example's dates table."})
    return analyze([], True, service_date, metric, method, None, None, "shapes", limit, offset)


def analyze(files, sample, service_date, metric, method, route_ids, direction_id,
            distance_method, limit, offset):
    methods = METRICS[metric]
    if method is None:
        method = methods[0]
    if method not in methods:
        return result({"error": f"For {metric}, choose one of: {', '.join(methods)}."})
    return run_analysis(files, sample=sample, operation="analyze", metric=metric, method=method,
                        date=service_date.isoformat(), route_ids=route_ids or [],
                        direction_id=direction_id, distance_method=distance_method,
                        limit=limit, offset=offset)


if __name__ == "__main__":
    mcp.run(transport="streamable-http")
