#!/usr/bin/env python3
"""Create an UNPUBLISHED Zenodo draft and upload the aggregate data.

The script never publishes. Review the draft on zenodo.org, then press
"Publish" yourself: that is the step that issues the (permanent) DOI.

    export ZENODO_TOKEN=...     # scope: deposit:write  (publishing not needed)
    export ZENODO_SANDBOX=1     # optional: dry run on sandbox.zenodo.org
                                # (separate account + token there)
    python3 replication/zenodo/upload_zenodo.py            # new draft
    python3 replication/zenodo/upload_zenodo.py <dep_id>   # resume an existing draft

Zenodo has a flat file list (no folders), so file names are used as they are.
"""
import json, os, sys, time, urllib.error, urllib.request
from pathlib import Path

HOST = "https://sandbox.zenodo.org" if os.environ.get("ZENODO_SANDBOX") else "https://zenodo.org"
TOKEN = os.environ.get("ZENODO_TOKEN") or sys.exit("Set ZENODO_TOKEN")
REPL = Path(__file__).resolve().parent.parent

METADATA = {
    "title": ('Replication data for "Gender in Teaching: Insights from Five Million '
              'Syllabi on Collaboration, Interdisciplinarity, and Reading Selections"'),
    "upload_type": "dataset",
    "description": (
        "<p>Aggregate data underlying every figure and table of the paper and its "
        "Supplementary Material (Blasco &amp; Orlandi): counts and shares of teaching "
        "teams by gender composition, year, field and country; observed vs simulated "
        "(gender-neutral) team compositions; regression estimates with standard errors "
        "and 95% confidence intervals; heterogeneity and robustness estimates; external "
        "benchmark series (OECD/Eurostat, NCES).</p>"
        "<p>The syllabus-level microdata are licensed by Open Syllabus "
        "(https://opensyllabus.org) and cannot be shared. <code>MANIFEST.csv</code> maps each "
        "file to the figure or table it reproduces; <code>README.md</code> documents the "
        "conventions; <code>export_aggregate_data.R</code> generates the files from the "
        "analysis outputs.</p>"
    ),
    "creators": [
        {"name": "Blasco, Andrea", "affiliation": "Joint Research Centre, European Commission"},
        {"name": "Orlandi, Elisa",
         "affiliation": "Joint Research Centre, European Commission; DULBEA, Université libre de Bruxelles"},
    ],
    "keywords": ["gender", "teaching teams", "syllabi", "interdisciplinarity"],
    "license": "cc-zero",
    "access_right": "open",
    "related_identifiers": [
        {"identifier": "https://github.com/mrblasco/gender-teaching-prefs",
         "relation": "isSupplementTo", "scheme": "url"},
        {"identifier": "https://papers.ssrn.com/sol3/papers.cfm?abstract_id=5284877",
         "relation": "isSupplementTo", "scheme": "url"},
    ],
}


def call(url, method="GET", body=None, ctype="application/json", tries=4):
    for attempt in range(1, tries + 1):
        req = urllib.request.Request(url, data=body, method=method, headers={
            "Authorization": f"Bearer {TOKEN}", "Content-Type": ctype})
        try:
            with urllib.request.urlopen(req, timeout=120) as r:
                data = r.read()
                return json.loads(data) if data else {}
        except urllib.error.HTTPError as e:
            if e.code >= 500 and attempt < tries:
                time.sleep(3 * attempt)
                continue
            sys.exit(f"{method} {url} -> {e.code}: {e.read().decode()[:500]}")
        except (urllib.error.URLError, TimeoutError, OSError) as e:
            if attempt == tries:
                sys.exit(f"{method} {url} failed after {tries} tries: {e}\n"
                         "Re-run the script: it resumes the same draft.")
            print(f"  ... retry {attempt} ({e})", flush=True)
            time.sleep(3 * attempt)


def find_draft():
    """Reuse an unpublished draft with our title, to avoid duplicates."""
    drafts = call(f"{HOST}/api/deposit/depositions?status=draft&size=100")
    for d in drafts if isinstance(drafts, list) else []:
        if d.get("title") == METADATA["title"] or \
           d.get("metadata", {}).get("title") == METADATA["title"]:
            return d
    return None


if len(sys.argv) > 1:
    dep = call(f"{HOST}/api/deposit/depositions/{sys.argv[1]}")
else:
    dep = find_draft()
    if dep:
        print(f"Found existing draft {dep['id']}: resuming it.")
        dep = call(f"{HOST}/api/deposit/depositions/{dep['id']}")
    else:
        dep = call(f"{HOST}/api/deposit/depositions", "POST", b"{}")
dep_id, bucket = dep["id"], dep["links"]["bucket"]
done = {f["filename"] for f in dep.get("files", [])}
print(f"Draft deposition {dep_id} on {HOST} ({len(done)} files already there)", flush=True)

# Metadata first, so the draft is complete even if a file upload stalls.
call(f"{HOST}/api/deposit/depositions/{dep_id}", "PUT",
     json.dumps({"metadata": METADATA}).encode())
print("Metadata set.", flush=True)

files = [REPL / "README.md", REPL / "R" / "export_aggregate_data.R"] + \
        sorted((REPL / "data").glob("*.csv"))
for f in files:
    if f.name in done:
        print(f"Skipping {f.name} (already uploaded)", flush=True)
        continue
    print(f"Uploading {f.name}", flush=True)
    call(f"{bucket}/{f.name}", "PUT", f.read_bytes(), "application/octet-stream")

print(f"\nDraft ready (NOT published): {HOST}/deposit/{dep_id}")
print("Review it, then press Publish to get the DOI, and send me the DOI.")
