#!/usr/bin/env python3
"""Launch an interactive Pi session in herdr-core (hc) and register it as a Herdr.app sidebar space."""

import argparse
import json
import os
import shutil
import subprocess
import sys
import uuid


def rpc_session():
    proc = subprocess.Popen(
        ["hc", "connect"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
    )

    def call(req_id: int, method: str, params: dict):
        proc.stdin.write(
            json.dumps({"jsonrpc": "2.0", "id": req_id, "method": method, "params": params}) + "\n"
        )
        proc.stdin.flush()
        while True:
            line = proc.stdout.readline()
            if not line:
                raise RuntimeError(f"EOF from hc connect during {method}")
            msg = json.loads(line)
            if msg.get("id") == req_id:
                if "error" in msg:
                    raise RuntimeError(f"RPC {method} error: {msg}")
                return msg["result"]

    return proc, call


def add_space(folder: str, label: str, terminal_addr: str) -> dict:
    proc, call = rpc_session()
    try:
        doc = call(1, "doc.get", {"name": "herdr-app"})
        value = doc["value"]
        sp_id = "sp" + uuid.uuid4().hex
        tb_id = "tb" + uuid.uuid4().hex
        p_id = "p" + uuid.uuid4().hex
        value["spaces"].append(
            {
                "folder": folder,
                "id": sp_id,
                "name": label,
                "tabs": [
                    {
                        "id": tb_id,
                        "name": "",
                        "root": {
                            "children": [
                                {
                                    "content": {"terminal": terminal_addr},
                                    "id": p_id,
                                    "size": {"weight": 1.0},
                                    "type": "block",
                                }
                            ],
                            "id": tb_id,
                            "type": "row",
                        },
                    }
                ],
            }
        )
        res = call(2, "doc.set", {"name": "herdr-app", "version": doc["version"], "value": value})
        return {"space_id": sp_id, "doc_version": res["version"]}
    finally:
        proc.stdin.close()
        proc.wait()


def remove_spaces(labels: set[str]) -> dict:
    proc, call = rpc_session()
    try:
        doc = call(1, "doc.get", {"name": "herdr-app"})
        value = doc["value"]
        before = len(value["spaces"])
        value["spaces"] = [sp for sp in value["spaces"] if sp.get("name") not in labels]
        removed = before - len(value["spaces"])
        res = call(2, "doc.set", {"name": "herdr-app", "version": doc["version"], "value": value})
        return {"removed": removed, "doc_version": res["version"]}
    finally:
        proc.stdin.close()
        proc.wait()


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    sub = parser.add_subparsers(dest="cmd", required=True)

    sp = sub.add_parser("spawn", help="Start a Pi terminal in hc and add it to Herdr.app's sidebar")
    sp.add_argument("--name", required=True, help="Unique hc terminal name (1-32 of a-z0-9-_)")
    sp.add_argument("--label", required=True, help="Sidebar space title in Herdr.app")
    sp.add_argument("--cwd", required=True, help="Main repository directory for Pi and sidebar grouping")
    sp.add_argument("--folder", help="Override sidebar folder (defaults to --cwd)")
    sp.add_argument("--model", default="gemini-4-neon", help="Pi model passed to --model (default: gemini-4-neon)")
    sp.add_argument("--extra-label", action="append", default=[], help="Extra hc label key=value")
    sp.add_argument("--prompt", help="Initial prompt to send once Pi is idle")
    sp.add_argument("--prompt-file", help="Path to a file containing the initial prompt")
    sp.add_argument("--timeout", type=int, default=45, help="Startup wait timeout in seconds")

    rm = sub.add_parser("remove", help="Remove sidebar space(s) and kill/remove their hc terminal(s)")
    rm.add_argument("--label", action="append", default=[], help="Space name to remove from herdr-app")
    rm.add_argument("--terminal", action="append", default=[], help="Terminal name or address to kill and rm")

    args = parser.parse_args()

    if args.cmd == "remove":
        out = {}
        if args.label:
            out["spaces"] = remove_spaces(set(args.label))
        killed = []
        for term in args.terminal:
            subprocess.run(["hc", "kill", term], capture_output=True, text=True)
            subprocess.run(["hc", "rm", term], capture_output=True, text=True)
            killed.append(term)
        out["terminals"] = killed
        print(json.dumps(out, indent=2))
        return 0

    pi_bin = shutil.which("pi")
    if not pi_bin:
        print("pi binary not found on PATH", file=sys.stderr)
        return 1

    prompt = args.prompt
    if args.prompt_file:
        with open(args.prompt_file, encoding="utf-8") as fh:
            prompt = fh.read()

    folder = args.folder or args.cwd
    env_args = ["env", f"PATH={os.environ['PATH']}"]
    if os.environ.get("PI_CODING_AGENT_DIR"):
        env_args.append(f"PI_CODING_AGENT_DIR={os.environ['PI_CODING_AGENT_DIR']}")

    run_cmd = [
        "hc", "run", "--json", "--bg", "--outlive-parent", "--no-notify", "--no-parent",
        "--name", args.name,
        "--cwd", args.cwd,
        "--label", f"where={args.label} / 1",
    ]
    for kv in args.extra_label:
        run_cmd.extend(["--label", kv])
    run_cmd.extend(env_args)
    run_cmd.append(pi_bin)
    if args.model:
        run_cmd.extend(["--model", args.model])

    term = json.loads(subprocess.check_output(run_cmd, text=True))
    addr = term["address"]
    space_info = add_space(folder=folder, label=args.label, terminal_addr=addr)

    result = {
        "name": args.name,
        "address": addr,
        "label": args.label,
        "cwd": args.cwd,
        "folder": folder,
        **space_info,
    }

    if prompt:
        subprocess.check_call(["hc", "wait", "--timeout", str(args.timeout), args.name])
        state = json.loads(subprocess.check_output(["hc", "get", "--json", args.name], text=True))
        status = state.get("status")
        if status == "blocked":
            result["sent"] = False
            result["blocked"] = True
            print(json.dumps(result, indent=2))
            return 2
        send_out = subprocess.check_output(["hc", "send", "--json", args.name, prompt], text=True)
        result["sent"] = json.loads(send_out)

    print(json.dumps(result, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
