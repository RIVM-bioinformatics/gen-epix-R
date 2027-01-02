"""Generate the R classes and their documentation from ``gen-epix-api``.

Run from any directory:

``python tools/generate_from_api.py``
    Write the R files and man pages from the recorded revision.
``python tools/generate_from_api.py --revision <ref>``
    Write them from another revision and record that revision.
``python tools/generate_from_api.py --check``
    Write into a temporary folder, compare, and change nothing.

``gen-epix-api`` must be a sibling folder with its ``.venv``. R is found via the
``RSCRIPT`` environment variable or ``Rscript`` on the ``PATH``; it needs the
``roxygen2`` package.
"""

from __future__ import annotations

import argparse
import filecmp
import io
import json
import os
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
APPS = ("commondb", "casedb", "seqdb", "omopdb")
REVISION_FILE = Path("inst") / "extdata" / "api-revision.txt"
MARKER = "API_DESCRIPTION_JSON="
# Docstring section headers of the Google style.
SECTIONS = {
    "Args", "Arguments", "Attributes", "Example", "Examples", "Note", "Notes", "Raises",
    "Returns", "Yields", "Model validation", "Model serialization",
}
ITEM_SECTIONS = {"Args", "Arguments", "Attributes", "Raises"}
PARAMETERS = {
    "command_class": "Command class, or its name.",
    "timeout_seconds": "Positive number of seconds.",
    "on_chunk": "Optional function that receives the text in chunks.",
}
RESERVED = {"self", "private", "super", "clone", "print", "equals", "to_list", "to_wire", "class_id", "initialize", "MODEL_CLASS"}


def find_backend_python(api_root: Path) -> Path:
    """Return the Python interpreter of the backend virtual environment."""
    venv = api_root / ".venv"
    for candidate in (venv / "bin" / "python", venv / "Scripts" / "python.exe"):
        if candidate.is_file():
            return candidate
    raise SystemExit(f"Backend virtual environment missing: {venv}")


def git(directory: Path, *args: str) -> str:
    return subprocess.run(
        ["git", "-C", str(directory), *args], capture_output=True, text=True, check=True
    ).stdout.strip()


def describe_api(api_root: Path, revision: str) -> dict:
    """Run the probe on a snapshot of the revision."""
    python = find_backend_python(api_root)
    with tempfile.TemporaryDirectory() as snapshot:
        archive = subprocess.run(
            ["git", "-C", str(api_root), "archive", "--format=tar", revision, "gen_epix", "pyproject.toml"],
            capture_output=True,
            check=True,
        ).stdout
        with tarfile.open(fileobj=io.BytesIO(archive)) as tar:
            tar.extractall(snapshot, filter="data")
        probe = Path(__file__).with_name("api_probe.py")
        env = dict(os.environ, PYTHONPATH=snapshot, PYTHONDONTWRITEBYTECODE="1", PYTHONHASHSEED="0")
        check = (
            "import pathlib, runpy, sys, gen_epix;"
            "assert pathlib.Path(gen_epix.__file__).resolve().is_relative_to(pathlib.Path(sys.argv[1]).resolve()),"
            " gen_epix.__file__;"
            "runpy.run_path(sys.argv[2], run_name='__main__')"
        )
        result = subprocess.run(
            [str(python), "-c", check, snapshot, str(probe)],
            cwd=snapshot,
            env=env,
            capture_output=True,
            text=True,
            encoding="utf-8",
        )
    if result.returncode != 0:
        raise SystemExit(f"The probe of gen-epix-api failed:\n{result.stderr[-4000:]}")
    line = next((x for x in result.stdout.splitlines() if x.startswith(MARKER)), None)
    if line is None:
        raise SystemExit(f"The probe gave no description:\n{result.stdout[-2000:]}")
    return json.loads(line[len(MARKER):])


def r_string(value: str) -> str:
    escaped = value.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n").replace("\t", "\\t")
    return f'"{escaped}"'


def r_value(value: object) -> str:
    if value is None:
        return "NULL"
    if value is True:
        return "TRUE"
    if value is False:
        return "FALSE"
    if isinstance(value, str):
        return r_string(value)
    if isinstance(value, int):
        return f"{value}L" if abs(value) < 2**31 else repr(float(value))
    if isinstance(value, float):
        return repr(value)
    if isinstance(value, list):
        return "c(" + ", ".join(r_value(x) for x in value) + ")"
    if isinstance(value, dict):
        return "list(" + ", ".join(f"{k} = {r_value(v)}" for k, v in value.items()) + ")"
    raise TypeError(value)


def r_type(kind: dict) -> str:
    name = kind["kind"]
    if name == "enum":
        codes = "" if kind["codes"] is None else f", codes = {r_value(kind['codes'])}"
        return f"t_enum({r_value(kind['values'])}{codes})"
    if name == "literal":
        return "t_literal(" + ", ".join(r_value(v) for v in kind["values"]) + ")"
    if name == "model":
        return "t_model(" + ", ".join(r_string(c) for c in kind["classes"]) + ")"
    if name == "list":
        extra = "".join(f", {key} = TRUE" for key in ("set", "nullable") if kind[key])
        return f"t_list({r_type(kind['item'])}{extra})"
    if name == "dict":
        return f"t_dict({r_type(kind['value'])})"
    return f"t_{name}"


def type_label(kind: dict, optional: bool) -> str:
    name = kind["kind"]
    if name == "model":
        label = " or ".join(kind["classes"])
    elif name == "enum":
        label = "one of " + ", ".join(kind["values"])
    elif name == "literal":
        label = "one of " + ", ".join(str(v) for v in kind["values"])
    elif name == "list":
        label = ("set of " if kind["set"] else "list of ") + type_label(kind["item"], False)
    elif name == "dict":
        label = "named values of " + type_label(kind["value"], False)
    else:
        label = name
    return f"{label} or NULL" if optional else label


def rd_escape(text: str) -> str:
    """Escape text for an Rd page written in a roxygen block without markdown."""
    text = text.replace("\\", "\\\\").replace("%", "\\%").replace("{", "\\{").replace("}", "\\}")
    return text.replace("@", "@@")


def rd_text(docstring: str | None) -> list[str]:
    """Convert a Google style docstring to Rd lines that keep all words."""
    if not docstring:
        return []
    lines = []
    section = None
    for raw in docstring.strip().split("\n"):
        text = raw.strip()
        header = text[:-1] if text.endswith(":") else None
        if header in SECTIONS and raw == raw.lstrip():
            section = header
            lines += ["", f"\\strong{{{header}:}}", "\\cr"]
            continue
        if not text:
            section = section if section in ITEM_SECTIONS else None
            lines.append("")
            continue
        indent = len(raw) - len(raw.lstrip())
        item = text.startswith(("- ", "* ")) or (section in ITEM_SECTIONS and indent <= 4 and ":" in text)
        if item and lines and lines[-1] not in ("", "\\cr"):
            lines.append("\\cr")
        lines.append(rd_escape(text))
    return lines


def roxygen_block(tags: list[str]) -> str:
    return "".join(f"#' {line}".rstrip() + "\n" for line in tags)


def tag(name: str, lines: list[str]) -> list[str]:
    return [f"{name}"] + (lines or ["."])


def field_items(fields: list[dict]) -> list[str]:
    items = []
    for field in fields:
        label = rd_escape(type_label(field["type"], field["optional"]))
        required = " Required." if field["required"] else ""
        description = rd_text(field["description"])
        items += [f"\\item{{\\code{{{field['name']}}}}}{{{label}.{required}"] + description + ["}"]
    return items


def field_code(field: dict) -> str:
    args = [r_type(field["type"])]
    for key in ("optional", "required", "json_string"):
        if field[key]:
            args.append(f"{key} = TRUE")
    if field["default"] is not None:
        args.append(f"default = {r_value(field['default'])}")
    for key in ("ge", "gt", "le", "lt", "min_length", "max_length"):
        if key in field:
            args.append(f"{key} = {r_value(field[key])}")
    return f"field_spec({', '.join(args)})"


def field_list(entry: dict) -> str:
    names = [f["name"] for f in entry["fields"]]
    clash = RESERVED & set(names)
    if clash:
        raise SystemExit(f"Field names of {entry['rname']} clash with R6: {sorted(clash)}")
    if not names:
        return "list()"
    body = ",\n".join(f"        `{f['name']}` = {field_code(f)}" for f in entry["fields"])
    return f"list(\n{body}\n    )"


MEMBER_LISTS = {
    "method": ("methods", "methods"),
    "computed": ("active", "active"),
    "property": ("active", "active"),
    "staticmethod": ("static", "static"),
    "classmethod": ("class_methods", "class_methods"),
}


def written_members(root: Path) -> dict[str, set[str]]:
    """Return the names in each hand-written member list ``<Owner>_<kind>``."""
    lists: dict[str, set[str]] = {}
    for path in sorted((root / "R").glob("base-members-*.R")):
        text = path.read_text(encoding="utf-8")
        for match in re.finditer(r"^(\w+_(?:methods|active|static|class_methods)) <- list\((.*?)^\)", text, re.M | re.S):
            lists[match.group(1)] = set(re.findall(r"^    (\w+) = ", match.group(2), re.M))
    return lists


def member_arguments(entry: dict, written: dict[str, set[str]]) -> list[str]:
    """Return the genepix_class arguments for the hand-written members of a class."""
    chosen: dict[str, list[str]] = {}
    for member in entry.get("members", []):
        suffix, argument = MEMBER_LISTS[member["kind"]]
        source = f"{member['owner']}_{suffix}"
        if member["name"] in written.get(source, set()):
            chosen.setdefault(argument, []).append(f"        {member['name']} = {source}${member['name']}")
    return [f"    {argument} = list(\n" + ",\n".join(lines) + "\n    )" for argument, lines in chosen.items()]


def member_items(entry: dict) -> list[str]:
    items = []
    for member in entry.get("members", []):
        static = member["kind"] in ("staticmethod", "classmethod")
        label = f"{entry['rname']}${member['name']}()" if static else member["name"]
        label += "" if static or member["kind"] != "method" else "()"
        items += [f"\\item{{\\code{{{label}}}}}{{"] + (rd_text(member["doc"]) or ["."]) + ["}"]
    return items


def class_code(entry: dict, written: dict[str, set[str]]) -> str:
    rname = entry["rname"]
    block = [
        "@noMd",
        f"@name {rname}",
        f"@title {entry['name']} ({entry['app']})",
        *tag("@description", rd_text(entry["doc"])),
    ]
    if entry["fields"]:
        block += ["@section Fields:", "\\describe{", *field_items(entry["fields"]), "}"]
    if entry.get("members"):
        block += ["@section Methods:", "\\describe{", *member_items(entry), "}"]
    block.append("@keywords internal")
    arguments = [f"    {r_string(entry['name'])}, {r_string(rname)}", f"    fields = {field_list(entry)}"]
    arguments += member_arguments(entry, written)
    if entry.get("constants"):
        arguments.append(f"    constants = {r_value(entry['constants'])}")
    code = f"{rname} <- genepix_class(\n" + ",\n".join(arguments) + "\n)\n"
    return roxygen_block(block) + "NULL\n\n" + code


def crud_code(entries: list[dict], app: str) -> str:
    block = [
        "@noMd",
        f"@name {app}_crud_commands",
        f"@title CRUD commands of {app}",
        "@description",
        "CRUD commands construct an operation on the objects of one model class. Pass them to",
        "the \\code{crud()} method of a client.",
        "@section Commands:",
        "\\describe{",
    ]
    for entry in entries:
        block += [f"\\item{{\\code{{{entry['name']}}}}}{{", *rd_text(entry["doc"]), f"Model class: {entry['model']}.", "}"]
    block += ["}", "@section Fields:", "\\describe{", *field_items(entries[0]["fields"]), "}", "@keywords internal"]
    code = [roxygen_block(block) + "NULL\n"]
    for entry in entries:
        code.append(
            f"{entry['rname']} <- genepix_class(\n    {r_string(entry['name'])}, {r_string(entry['rname'])},\n"
            f"    fields = {field_list(entry)},\n"
            f"    private_members = list(.model_id = {r_string(entry['model'])}),\n"
            f"    inherit_class = GenepixCrudCommand\n)\n"
        )
    return "\n".join(code)


def enum_code(enums: list[dict], namespaces: dict) -> str:
    parts = []
    by_name = {e["rname"]: e for e in enums}
    for app in APPS:
        names = namespaces[app]["enum"]
        block = [
            "@noMd",
            f"@name {app}_enum",
            f"@title Enumerations of {app}",
            f"@description Allowed values of the enumeration fields of {app}.",
            "@format A named list of named character vectors.",
            "@section Enumerations:",
            "\\describe{",
        ]
        entries = []
        for name in sorted(names):
            enum = by_name[names[name]]
            block += [f"\\item{{\\code{{{name}}}}}{{", *rd_text(enum["doc"]), "Values: " + rd_escape(", ".join(enum["values"])) + ".", "}"]
            values = ", ".join(f"`{m}` = {r_string(v)}" for m, v in zip(enum["members"], enum["values"]))
            entries.append(f"    `{name}` = c({values})")
        block += ["}", "@export"]
        parts.append(roxygen_block(block) + f"{app}_enum <- list(\n" + ",\n".join(entries) + "\n)\n")
    return "\n".join(parts)


def namespace_code(namespaces: dict) -> str:
    parts = []
    for app in APPS:
        for kind, label in (("model", "Domain model"), ("command", "Command")):
            entries = namespaces[app][kind]
            block = [
                "@noMd",
                f"@name {app}_{kind}",
                f"@title {label} classes of {app}",
                f"@description The {label.lower()} classes of {app}, by their Python name. Create an object with",
                f"\\code{{{app}_{kind}$<Name>$new(...)}}.",
                "@format A named list of R6 classes.",
                "@export",
            ]
            body = ",\n".join(f"    `{name}` = {entries[name]}" for name in sorted(entries))
            parts.append(roxygen_block(block) + f"{app}_{kind} <- list(\n{body}\n)\n")
    return "\n".join(parts)


def catalog_code(catalog: dict) -> str:
    """Render the CRUD routes and default timeouts of each application."""
    routes, timeouts = [], []
    for app in APPS:
        entries = ",\n".join(
            f"        `{name}` = c(path = {r_string(route['path'])}, id_field = {r_string(route['id_field'])})"
            for name, route in sorted(catalog[app]["routes"].items())
        )
        routes.append(f"    {app} = list(\n{entries}\n    )")
        values = ", ".join(f"{name} = {value!r}" for name, value in sorted(catalog[app]["timeouts"].items()))
        timeouts.append(f"    {app} = list({values})")
    return (
        "# Paths are relative to the route prefix /v1.\n"
        "CRUD_ROUTES <- list(\n" + ",\n".join(routes) + "\n)\n\n"
        "# Default request timeouts of create_client() in seconds, by command class.\n"
        "DEFAULT_HTTP_TIMEOUTS <- list(\n" + ",\n".join(timeouts) + "\n)\n"
    )


def r_client_files(root: Path) -> dict[str, str]:
    """Return the source of each client class file that exists."""
    names = {"BaseClient": "base-client.R", "CommondbClient": "commondb-client.R",
             "CasedbClient": "casedb-client.R", "SeqdbClient": "seqdb-client.R",
             "OmopdbClient": "omopdb-client.R"}
    sources = {}
    for client, filename in names.items():
        path = root / "R" / filename
        if path.is_file():
            text = path.read_text(encoding="utf-8")
            if re.search(rf"^{client} <- R6::R6Class\(", text, re.M):
                sources[client] = text
    return sources


def client_docs_code(clients: dict, sources: dict[str, str]) -> str:
    """Document the client methods that the R classes define."""
    parts = []
    for client, methods in sorted(clients.items()):
        source = sources.get(client)
        if source is None:
            continue
        app = client.removesuffix("Client").lower()
        for method in methods:
            name = method["r_name"]
            if not re.search(rf"^\s+{name} = function\(", source, re.M):
                continue
            block = ["@noMd", f"@R6method {client}${name}", *tag("@description", rd_text(method["doc"]))]
            formals = re.search(rf"^\s+{name} = function\(([^)]*)\)", source, re.M).group(1)
            for parameter in [p.split("=")[0].strip() for p in formals.split(",") if p.strip()]:
                if parameter == "cmd":
                    classes = " or ".join(
                        f"\\code{{{app}_command${c.split('_', 1)[1]}}}" for c in method["commands"]
                    ) or "CRUD command"
                    block.append(f"@param cmd A command: {classes}.")
                else:
                    block.append(f"@param {parameter} {PARAMETERS.get(parameter, 'See the Python method.')}")
            parts.append(roxygen_block(block) + "NULL\n")
    return "\n".join(parts)


def render(description: dict, revision: str, root: Path) -> dict[Path, str]:
    header = "# Generated by tools/generate_from_api.py; do not edit by hand.\n\n"
    classes = description["classes"]
    files: dict[Path, str] = {}
    written = written_members(root)
    for app in ("common", *APPS):
        models = [c for c in classes if c["app"] == app and c["kind"] == "model"]
        commands = [c for c in classes if c["app"] == app and c["kind"] == "command"]
        crud = [c for c in classes if c["app"] == app and c["kind"] == "crud_command"]
        if models:
            files[Path("R") / f"generated-models-{app}.R"] = header + "\n".join(class_code(c, written) for c in models)
        if commands or crud:
            body = [class_code(c, written) for c in commands]
            if crud:
                body.append(crud_code(crud, app))
            files[Path("R") / f"generated-commands-{app}.R"] = header + "\n".join(body)
    files[Path("R") / "generated-enums.R"] = header + enum_code(description["enums"], description["namespaces"])
    files[Path("R") / "generated-namespaces.R"] = header + namespace_code(description["namespaces"])
    files[Path("R") / "generated-catalog.R"] = header + catalog_code(description["catalog"])
    files[Path("R") / "generated-client-docs.R"] = header + client_docs_code(description["clients"], r_client_files(root))
    files[REVISION_FILE] = revision + "\n"
    return files


def write(root: Path, files: dict[Path, str]) -> None:
    # roxygenise() deletes the man pages that it no longer writes.
    for old in (root / "R").glob("generated-*.R"):
        if old.relative_to(root) not in files:
            old.unlink()
    for relative, text in files.items():
        path = root / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8", newline="\n")


def roxygenise(root: Path) -> None:
    rscript = os.environ.get("RSCRIPT") or shutil.which("Rscript")
    if not rscript:
        raise SystemExit("Rscript not found; set the RSCRIPT environment variable.")
    code = (
        "roxygen2::roxygenise(commandArgs(trailingOnly = TRUE)[[1]], "
        "roclets = c('collate', 'namespace', 'rd'))"
    )
    result = subprocess.run([rscript, "-e", code, str(root)], capture_output=True, text=True, encoding="utf-8", errors="replace")
    if result.returncode != 0:
        raise SystemExit(f"roxygen2 failed:\n{result.stdout[-3000:]}\n{result.stderr[-3000:]}")
    problems = [line for line in (result.stdout + result.stderr).splitlines() if line.startswith("✖")]
    if problems:
        raise SystemExit("roxygen2 reported problems:\n" + "\n".join(problems[:30]))


def managed_files(root: Path) -> set[Path]:
    found = {p.relative_to(root) for p in (root / "R").glob("generated-*.R")}
    found |= {p.relative_to(root) for p in (root / "man").glob("*.Rd")}
    found |= {Path("NAMESPACE"), REVISION_FILE}
    return {p for p in found if (root / p).is_file()}


def same_text(first: Path, second: Path) -> bool:
    return first.read_text(encoding="utf-8").replace("\r\n", "\n") == second.read_text(encoding="utf-8").replace("\r\n", "\n")


def check(root: Path, files: dict[Path, str]) -> list[str]:
    with tempfile.TemporaryDirectory() as directory:
        copy = Path(directory) / root.name
        for name in ("R", "man", "inst"):
            shutil.copytree(root / name, copy / name)
        for name in ("DESCRIPTION", "NAMESPACE"):
            shutil.copy(root / name, copy / name)
        write(copy, files)
        roxygenise(copy)
        differences = []
        for relative in sorted(managed_files(root) | managed_files(copy)):
            if not (root / relative).is_file():
                differences.append(f"missing: {relative}")
            elif not (copy / relative).is_file():
                differences.append(f"not generated: {relative}")
            elif not same_text(root / relative, copy / relative):
                differences.append(f"different: {relative}")
    return differences


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--api-root", type=Path, default=ROOT.parent / "gen-epix-api")
    parser.add_argument("--revision", help="Revision of gen-epix-api; default: the recorded one.")
    parser.add_argument("--check", action="store_true", help="Compare without changing files.")
    parser.add_argument("--description", type=Path, help="Also write the description of the API as JSON.")
    args = parser.parse_args()
    api_root = args.api_root.resolve()
    if not (api_root / "gen_epix").is_dir():
        raise SystemExit(f"gen-epix-api not found at {api_root}")
    recorded = ROOT / REVISION_FILE
    revision = args.revision or (recorded.read_text(encoding="utf-8").strip() if recorded.is_file() else None)
    if not revision:
        raise SystemExit("No recorded revision; pass --revision.")
    revision = git(api_root, "rev-parse", f"{revision}^{{commit}}")
    description = describe_api(api_root, revision)
    if args.description:
        args.description.write_text(json.dumps(description, indent=1), encoding="utf-8")
    files = render(description, revision, ROOT)
    if args.check:
        differences = check(ROOT, files)
        print("\n".join(differences) if differences else f"Up to date with gen-epix-api {revision}.")
        return 1 if differences else 0
    write(ROOT, files)
    roxygenise(ROOT)
    counts = {kind: sum(1 for c in description["classes"] if c["kind"] == kind) for kind in ("model", "command", "crud_command")}
    print(f"Generated from gen-epix-api {revision}: {counts}, {len(description['enums'])} enumerations.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
