"""Call CAPEnewsindex from R and transfer its result as JSON."""

import json
import sys
from dataclasses import asdict
from pathlib import Path


def build(request):
    try:
        import CAPEnewsindex as ni
        import pandas as pd
        from CAPEnewsindex.index import History
    except ImportError as error:
        raise RuntimeError(
            "Install CAPEnewsindex in the selected Python environment "
            "with python -m pip install CAPEnewsindex."
        ) from error

    def table(frame):
        if frame is None:
            return None
        result = {}
        for name, column in frame.items():
            if pd.api.types.is_bool_dtype(column):
                kind = "logical"
            elif pd.api.types.is_integer_dtype(column):
                kind = "integer"
            elif pd.api.types.is_numeric_dtype(column):
                kind = "number"
            else:
                kind = "text"
            result[name] = {
                "type": kind,
                "values": column.astype(object).where(column.notna(), None).tolist(),
            }
        return result

    args = request["args"]
    for name in request["frames"]:
        args[name] = pd.DataFrame(args[name])
    if request["history"]:
        history = args["history"]
        history["mu"] = dict(history["mu"])
        history["sigma"] = dict(history["sigma"])
        args["history"] = History(**history)
    result = ni.build_index(**args)
    fields = (
        "country", "no_history", "groups", "groups_no_history",
        "counts", "keywords", "skipped_files",
    )
    payload = {field: table(getattr(result, field)) for field in fields}
    payload["history"] = asdict(result.history) if result.history is not None else None
    payload["settings"] = result.settings
    payload["measure"] = result.measure
    return payload


def main(input_path, output_path):
    request = json.loads(Path(input_path).read_text(encoding="utf-8"))
    try:
        response = {"result": build(request)}
    except Exception as error:
        response = {"error": str(error)}
    with Path(output_path).open("w", encoding="utf-8") as stream:
        json.dump(response, stream, ensure_ascii=False, allow_nan=False)


if __name__ == "__main__":
    main(*sys.argv[1:])
