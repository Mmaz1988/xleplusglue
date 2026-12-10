"""Reading a testsuite file as the regression view does (clean-up D8): one parser for the scripts."""
import json
import re


def read_testsuite(path):
    """Items as {id, premises, conclusion, gold}, numbered n0, n1, ... like the regression view:
    the block format ({ premises ==== conclusion >>> label }, # comments) or its JSON (premises,
    conclusion, gold_label). A reading-only item (no ====) has neither a conclusion nor a label."""
    if path.endswith(".json"):
        return [{"id": item.get("id") or f"n{i}", "premises": item["premises"],
                 "conclusion": item["conclusion"] if isinstance(item["conclusion"], list) else [item["conclusion"]],
                 "gold": str(item.get("gold_label"))} for i, item in enumerate(json.load(open(path)))]
    items = []
    lines = [line for line in open(path).read().splitlines() if not line.strip().startswith("#")]
    for block in re.findall(r"\{(.*?)\}", "\n".join(lines), re.S):
        body = [line.strip() for line in block.strip().splitlines() if line.strip()]
        split = body.index("====") if "====" in body else len(body)
        label = next((line[3:].strip() for line in body if line.startswith(">>>")), None)
        items.append({"id": f"n{len(items)}", "premises": [line for line in body[:split] if not line.startswith(">>>")],
                      "conclusion": [line for line in body[split + 1:] if not line.startswith(">>>")],
                      "gold": label})
    return items
