"""Download only platform attachments and check archives before R reads them."""

import os
import stat
import time
import urllib.error
import urllib.parse
import urllib.request
import zipfile

MAX_DOWNLOAD = 25 * 1024**2
MAX_UNCOMPRESSED = 200 * 1024**2


class NoRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, req, fp, code, msg, headers, newurl):
        return None


def download_feed(download_url, destination):
    allowed = set(os.environ.get("GTFS_ATTACHMENT_HOSTS", "").lower().split())
    try:
        url = urllib.parse.urlsplit(download_url)
        valid = (
            url.scheme == "https" and url.hostname in allowed
            and url.username is None and url.password is None
            and url.port in (None, 443) and not url.fragment
        )
    except ValueError:
        valid = False
    if not valid:
        raise ValueError("Use a ChatGPT ZIP attachment from a configured file host.")

    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}), NoRedirect())
    deadline = time.monotonic() + 25
    total = 0
    try:
        with opener.open(download_url, timeout=5) as response, destination.open("wb") as output:
            while chunk := response.read1(65536):
                total += len(chunk)
                if total > MAX_DOWNLOAD:
                    raise ValueError("The GTFS ZIP exceeds 25 MiB.")
                if time.monotonic() > deadline:
                    raise ValueError("The attachment download timed out.")
                output.write(chunk)
    except (urllib.error.URLError, OSError):
        raise ValueError("Could not retrieve the attachment. Attach the ZIP again.") from None
    check_archive(destination)


def check_archive(path):
    try:
        with zipfile.ZipFile(path) as archive:
            entries = archive.infolist()
            if len(entries) > 128 or sum(item.file_size for item in entries) > MAX_UNCOMPRESSED:
                raise ValueError("The ZIP exceeds 128 entries or 200 MiB uncompressed.")
            names = set()
            for item in entries:
                name = item.filename
                if (
                    item.is_dir() or "/" in name or "\\" in name or ":" in name
                    or any(ord(char) < 32 for char in name) or name in (".", "..")
                    or name != item.orig_filename or name in names
                    or stat.S_ISLNK(item.external_attr >> 16) or item.flag_bits & 1
                    or item.compress_type not in (zipfile.ZIP_STORED, zipfile.ZIP_DEFLATED)
                ):
                    raise ValueError("Use a flat GTFS ZIP with unique, unencrypted table files.")
                names.add(name)
            required = {"agency.txt", "routes.txt", "trips.txt", "stops.txt", "stop_times.txt"}
            if not required <= names or not {"calendar.txt", "calendar_dates.txt"} & names:
                raise ValueError("The ZIP is missing required GTFS schedule tables.")
    except zipfile.BadZipFile:
        raise ValueError("The attachment is not a readable ZIP archive.") from None
