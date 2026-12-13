"""CLI for verso2quarto: Verso Manual -> Quarto Book converter."""

from __future__ import annotations

import argparse
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


def _repo_root() -> Path:
    return Path(__file__).resolve().parents[2]


def _find_exporter_bin(verso2quarto_dir: Path) -> Path:
    candidate = verso2quarto_dir / ".lake" / "build" / "bin" / "verso2quarto-export"
    if candidate.exists():
        return candidate
    raise FileNotFoundError(
        f"verso2quarto-export binary not found at {candidate}. "
        f"Run `lake build` in {verso2quarto_dir} first."
    )


def _detect_lake_exe(book_dir: Path) -> str | None:
    """Best-effort detection of the primary lean_exe target in a Verso book directory."""
    lakefile_lean = book_dir / "lakefile.lean"
    if lakefile_lean.exists():
        text = lakefile_lean.read_text(encoding="utf-8")
        m = re.search(r"lean_exe\s+(?:«([^»]+)»|([A-Za-z0-9_'-]+))", text)
        if m:
            return m.group(1) or m.group(2)

    lakefile_toml = book_dir / "lakefile.toml"
    if lakefile_toml.exists():
        text = lakefile_toml.read_text(encoding="utf-8")
        m = re.search(r'\[\[lean_exe\]\][^\[]*?name\s*=\s*"([^"]+)"', text, re.DOTALL)
        if m:
            return m.group(1)

    # Fallback: if Main.lean exists, Lake often defaults executable name to package name
    if lakefile_lean.exists():
        text = lakefile_lean.read_text(encoding="utf-8")
        m = re.search(r"package\s+(?:«([^»]+)»|([A-Za-z0-9_'-]+))", text)
        if m and (book_dir / "Main.lean").exists():
            return m.group(1) or m.group(2)

    return None


def _copy_static_assets(book_dir: Path, output_dir: Path) -> None:
    static_src = book_dir / "static"
    if static_src.is_dir():
        static_dst = output_dir / "static"
        shutil.copytree(static_src, static_dst, dirs_exist_ok=True)


def run_from_state(
    state_file: Path,
    output_dir: Path,
    depth: int = 1,
    no_callouts: bool = False,
    title: str | None = None,
    static_dir: Path | None = None,
) -> None:
    exporter = _find_exporter_bin(_repo_root())
    cmd = [str(exporter), str(state_file.resolve()), str(output_dir.resolve()), "--depth", str(depth)]
    if no_callouts:
        cmd.append("--no-callouts")
    if title:
        cmd.extend(["--title", title])

    subprocess.run(cmd, check=True)
    if static_dir and static_dir.is_dir():
        shutil.copytree(static_dir, output_dir / "static", dirs_exist_ok=True)


def run_convert(
    book_dir: Path,
    output_dir: Path,
    exe_name: str | None = None,
    depth: int = 1,
    no_callouts: bool = False,
    title: str | None = None,
    keep_state: Path | None = None,
) -> None:
    book_dir = book_dir.resolve()
    output_dir = output_dir.resolve()

    exe = exe_name or _detect_lake_exe(book_dir)
    if not exe:
        raise RuntimeError(
            f"Could not detect a `lean_exe` target in {book_dir}. "
            "Pass `--exe <target-name>` explicitly."
        )

    with tempfile.TemporaryDirectory(prefix="verso2quarto-") as tmp:
        tmp_path = Path(tmp)
        state_file = keep_state.resolve() if keep_state else (tmp_path / "verso-state.json")
        state_file.parent.mkdir(parents=True, exist_ok=True)
        tmp_out = tmp_path / "verso-out"

        lake_cmd = [
            "lake",
            "exe",
            exe,
            "--delay-html-multi",
            str(state_file),
            "--without-html-single",
            "--without-tex",
            "--output",
            str(tmp_out),
        ]
        print(f"[verso2quarto] Running in {book_dir}: {' '.join(lake_cmd)}")
        subprocess.run(lake_cmd, cwd=book_dir, check=True)

        run_from_state(
            state_file=state_file,
            output_dir=output_dir,
            depth=depth,
            no_callouts=no_callouts,
            title=title,
            static_dir=book_dir / "static",
        )


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        prog="verso2quarto",
        description="Convert Lean 4 Verso Manual projects to Quarto Book format.",
    )
    sub = parser.add_subparsers(dest="command", required=True)

    p_convert = sub.add_parser(
        "convert",
        help="Run a Verso Manual project via Lake to export its semantic AST and generate a Quarto Book.",
    )
    p_convert.add_argument("book_dir", type=Path, help="Path to the Verso book directory (containing lakefile.lean/toml)")
    p_convert.add_argument("-o", "--output", type=Path, required=True, help="Output directory for the Quarto Book")
    p_convert.add_argument("--exe", type=str, default=None, help="Lake executable target name (auto-detected if omitted)")
    p_convert.add_argument("--depth", type=int, default=1, help="Part split depth (default: 1)")
    p_convert.add_argument("--no-callouts", action="store_true", help="Render Lean output as plain code blocks instead of Quarto callouts")
    p_convert.add_argument("--title", type=str, default=None, help="Override book title in _quarto.yml")
    p_convert.add_argument("--save-state", type=Path, default=None, help="Optional path to keep the intermediate Verso SavedState JSON")

    p_state = sub.add_parser(
        "from-state",
        help="Generate a Quarto Book directly from an existing Verso SavedState JSON file.",
    )
    p_state.add_argument("state_file", type=Path, help="Path to Verso SavedState JSON (from --delay-html-multi)")
    p_state.add_argument("-o", "--output", type=Path, required=True, help="Output directory for the Quarto Book")
    p_state.add_argument("--depth", type=int, default=1, help="Part split depth (default: 1)")
    p_state.add_argument("--no-callouts", action="store_true", help="Render Lean output as plain code blocks instead of Quarto callouts")
    p_state.add_argument("--title", type=str, default=None, help="Override book title in _quarto.yml")
    p_state.add_argument("--static-dir", type=Path, default=None, help="Optional static assets directory to copy")

    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)

    try:
        if args.command == "convert":
            run_convert(
                book_dir=args.book_dir,
                output_dir=args.output,
                exe_name=args.exe,
                depth=args.depth,
                no_callouts=args.no_callouts,
                title=args.title,
                keep_state=args.save_state,
            )
        elif args.command == "from-state":
            run_from_state(
                state_file=args.state_file,
                output_dir=args.output,
                depth=args.depth,
                no_callouts=args.no_callouts,
                title=args.title,
                static_dir=args.static_dir,
            )
        return 0
    except Exception as exc:
        print(f"[verso2quarto] Error: {exc}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
