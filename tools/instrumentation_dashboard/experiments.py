"""Parse instrumentation run names and match sparse experiment grids."""
from collections import Counter, defaultdict
from pathlib import Path
import re


MANUAL = ""
PATTERN = re.compile(
    r"(?P<name>.+?)-nodes(?P<nodes>[0-9]+)-tasks(?P<tasks>[0-9]+)"
    r"(?:-(?P<extra>.+))?"
)


def parse_run(path):
    name = Path(path).name.removesuffix(".h5")
    job = re.search(r"_([0-9]+)$", name)
    match = PATTERN.fullmatch(name[:job.start()] if job else name)
    if not match:
        return None
    params = {key: match[key] for key in ("nodes", "tasks")}
    extra = match["extra"].split("-") if match["extra"] else []
    if len(extra) % 2 or not all(extra):
        return None
    for key, value in zip(extra[::2], extra[1::2]):
        if key in params:
            return None
        params[key] = value
    return {
        "name": match["name"], "params": params, "path": str(path),
        "job": job[1] if job else None,
    }


def experiments(files):
    groups = defaultdict(list)
    # A virtual all-ranks path replaces its individual parts in guided mode.
    bases = {f["value"] for f in files if not f["value"].endswith(".h5")}
    for item in files:
        path = item["value"]
        if re.sub(r"_[0-9]+\.h5$", "", path) in bases and path not in bases:
            continue
        run = parse_run(path)
        if run:
            groups[run["name"]].append(run)
    return dict(groups)


def parameters(runs):
    return list(dict.fromkeys(k for r in runs for k in r["params"]))


def sort_key(value):
    if value.isascii() and value.isdigit():
        return (0, int(value), value)
    return (1, value.casefold(), value)


def values(runs, key):
    return sorted({r["params"].get(key, "") for r in runs}, key=sort_key)


def by_path(runs, path):
    return next((r for r in runs if r["path"] == path), None)


def comparison_key(runs, first, second, preferred):
    keys = parameters(runs)
    a, b = by_path(runs, first), by_path(runs, second)
    if a and b:
        diff = [k for k in keys if a["params"].get(k) != b["params"].get(k)]
        if len(diff) == 1:
            return diff[0]
    if preferred in keys:
        return preferred
    return max(keys, key=lambda k: len(values(runs, k)))


def fixed_values(run, keys):
    return {k: run["params"].get(k, "") for k in keys}


def matching_runs(runs, variable, requested, changed=None, maximize=False):
    """Honor the edited field, then minimize changes to other controls."""
    keys = [k for k in parameters(runs) if k != variable]
    groups = defaultdict(list)
    for run in runs:
        fixed = fixed_values(run, keys)
        if changed in fixed and fixed[changed] != requested[changed]:
            continue
        groups[tuple(fixed.items())].append(run)

    def score(item):
        config, candidates = item
        matches = sum(requested.get(k) == v for k, v in config)
        options = len(values(candidates, variable))
        # Prefer a usable comparison when the user changes the variable.
        return (maximize and options > 1, matches, options)

    config, candidates = max(groups.items(), key=score)
    candidates.sort(key=lambda r: sort_key(r["params"].get(variable, "")))
    return dict(config), candidates


def run_options(candidates, variable):
    counts = Counter(r["params"].get(variable, "") for r in candidates)
    options = []
    for run in candidates:
        value = run["params"].get(variable, "")
        label = value or "Not set"
        if counts[value] > 1:
            suffix = run["job"] or Path(run["path"]).name
            label += f" · {suffix}"
        options.append({"label": label, "value": run["path"]})
    return options


def pick_run(candidates, variable, previous, optional=False):
    if previous:
        exact = by_path(candidates, previous)
        if exact:
            return previous
        old = parse_run(previous)
        if old:
            for run in candidates:
                if run["params"].get(variable) == old["params"].get(variable):
                    return run["path"]
    return "" if optional else candidates[0]["path"]
