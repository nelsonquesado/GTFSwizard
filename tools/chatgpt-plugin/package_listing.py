"""Build the upload ZIP after a public MCP endpoint has been deployed."""

import argparse
import json
from pathlib import Path
from urllib.parse import urlsplit
from zipfile import ZIP_DEFLATED, ZipFile

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--endpoint", required=True)
parser.add_argument("--privacy", required=True)
parser.add_argument("--terms", required=True)
parser.add_argument("--output", type=Path, required=True)
args = parser.parse_args()
for value in (args.endpoint, args.privacy, args.terms):
    url = urlsplit(value)
    if url.scheme != "https" or not url.hostname or url.username is not None or url.fragment:
        parser.error("Use published HTTPS URLs without credentials or fragments.")

root = Path(__file__).resolve().parent / "listing"
if args.output.resolve().is_relative_to(root):
    parser.error("Place the output ZIP outside the listing source directory.")
manifest = json.loads((root / "plugin.json").read_text())
interface = manifest["extensions"]["com.openai"]["interface"]
interface.update(
    websiteURL="https://nelsonquesado.github.io/GTFSwizard/",
    supportURL="https://github.com/nelsonquesado/GTFSwizard/issues",
    privacyPolicyURL=args.privacy,
    termsOfServiceURL=args.terms,
)
config = json.loads((root / "mcp.json").read_text())
config["mcpServers"]["gtfswizard"]["url"] = args.endpoint
with ZipFile(args.output, "x", compression=ZIP_DEFLATED) as archive:
    archive.writestr("plugin.json", json.dumps(manifest, indent=2))
    archive.writestr("mcp.json", json.dumps(config, indent=2))
    for part in ("skills", "assets"):
        for path in sorted((root / part).rglob("*")):
            if path.is_file():
                archive.write(path, path.relative_to(root))
