"""Download the four upstream release inputs; verify hashes against the snapshot manifest."""
import argparse
from pathlib import Path
import json
import urllib.request
from backtest import BASE, FILES, sha256

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--data-dir", type=Path, default=Path("data"))
parser.add_argument("--manifest", type=Path, default=Path("results/summary.json"))
parser.add_argument("--allow-new-snapshot", action="store_true")
args = parser.parse_args()
args.data_dir.mkdir(parents=True, exist_ok=True)
expected = json.loads(args.manifest.read_text())["files"] if args.manifest.exists() else {}
if not expected and not args.allow_new_snapshot:
    parser.error("Snapshot manifest missing; use --allow-new-snapshot for a new analysis")
for name in FILES:
    path = args.data_dir / name
    if not path.exists():
        temp = path.with_suffix(path.suffix + ".part")
        urllib.request.urlretrieve(f"{BASE}/{name}", temp)
        temp.replace(path)
    actual = sha256(path)
    if not args.allow_new_snapshot and actual != expected.get(name):
        raise SystemExit(f"{name}: upstream file changed (hash {actual}); "
                         "do not silently treat new inputs as the original snapshot. "
                         "Use the original file or --allow-new-snapshot to rerun.")
    print(name, actual)
