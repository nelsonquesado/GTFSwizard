# GTFSwizard for ChatGPT

The plugin exposes scheduled transit analysis from GTFS ZIP attachments through a stateless MCP server. Each analysis calls the R package from this checkout. The R package build excludes this directory.

| Tool | Result |
| --- | --- |
| `inspect_gtfs` | Route IDs, active dates, or service patterns, plus feed counts |
| `analyze_gtfs` | Headways, departure frequency, duration, distance, speed, dwell, active fleet, or first departures for one service date |
| `compare_gtfs` | Route- or network-level changes in departures, vehicle-hours, vehicle-km, span, mean headway, and peak active fleet |
| `explore_fortaleza_example` | The historical Fortaleza rail data included in the package, with zero uploads required |

Analysis accepts route IDs and direction filters. Hourly summaries use the package's bins, and results include paging information. Imports use GTFSwizard's strict mode and return errors for invalid inputs without applying automatic repairs.

## Run and connect

Build from the GTFSwizard repository root. Configure the exact platform attachment hostnames confirmed in a development test, separated by spaces. Start without that setting to try the bundled example.

```sh
docker build -f tools/chatgpt-plugin/Dockerfile -t gtfswizard-mcp .
docker run --rm --read-only --tmpfs /tmp:rw,size=512m \
  --memory=2g --cpus=2 --pids-limit=128 \
  -p 127.0.0.1:8000:8000 -e GTFS_ATTACHMENT_HOSTS gtfswizard-mcp
```

The MCP path is `/mcp`. Deploy the image behind a public HTTPS reverse proxy with request-size limits, rate limiting, and sufficient request time for two attachments and the R calculation. Restrict outbound traffic to the platform file hosts and block private and metadata addresses at the network layer. The downloader accepts only exact configured HTTPS hosts, disables redirects, and caps archive size. Each call uses a temporary directory destroyed when the call finishes. Keep proxy and application logs free of attachment URLs and feed content. Confirm the actual hosting, monitoring, and data retention arrangements before publishing a privacy notice.

Test the real attachment flow in ChatGPT before submission, including two separate attachments for scenario comparison. Tools return results as structured data without an interactive widget.

## Package and submit

Run this from the repository root with the deployed endpoint and published policy URLs.

```sh
python3 tools/chatgpt-plugin/package_listing.py \
  --endpoint https://YOUR-HOST/mcp \
  --privacy https://YOUR-HOST/privacy \
  --terms https://YOUR-HOST/terms \
  --output /tmp/gtfswizard-plugin.zip
```

Upload the ZIP through the OpenAI Platform Plugins dashboard using **With MCP**. Connect and scan the endpoint, verify its domain, and provide the review inputs and a reviewer-accessible recording. Publishing requires an eligible verified developer identity and approval. See the [submission guide](https://developers.openai.com/plugins/deploy/submission).

### Review cases

Choose real fixture attachments and active dates before submitting these cases.

| Type | Scenario | Expected behavior |
| --- | --- | --- |
| Positive | List active dates in the Fortaleza rail example | Return labeled historical dates without an attachment |
| Positive | List route IDs in an attached feed | Return those IDs and page metadata |
| Positive | Compute headways on an active date for one route and direction | Return scheduled minutes and identify the date and selection |
| Positive | Calculate route-level scheduled fleet on an active date | Return simultaneous scheduled service counts |
| Positive | Compare two ZIPs with the same active date | Return ordered baseline and scenario metrics and changes |
| Negative | Request headways on a date with no active service | Report that the date is unavailable |
| Negative | Attach a ZIP without GTFS tables | Report that required tables are missing |
| Negative | Request fleet with the headway-only `by_stop` method | Return the supported fleet methods |
