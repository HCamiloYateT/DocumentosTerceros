from __future__ import annotations

import argparse
import hashlib
import json
import re
import tempfile
from pathlib import Path
from typing import Any

from pypdf import PdfReader, PdfWriter
from reportlab.lib.colors import black, white
from reportlab.pdfgen import canvas


def _effective_field(widget: Any) -> Any:
    parent = widget.get("/Parent")
    return parent.get_object() if parent else widget


def _field_name(widget: Any) -> str:
    field = _effective_field(widget)
    return str(field.get("/T") or widget.get("/T") or "").strip()


def _widgets(reader: PdfReader) -> list[dict[str, Any]]:
    result: list[dict[str, Any]] = []
    for page_number, page in enumerate(reader.pages, 1):
        annotations = page.get("/Annots") or []
        annotations = annotations.get_object() if hasattr(annotations, "get_object") else annotations
        for reference in annotations:
            widget = reference.get_object()
            if str(widget.get("/Subtype")) != "/Widget":
                continue
            field = _effective_field(widget)
            name = _field_name(widget)
            if not name:
                continue
            rect = [float(value) for value in widget.get("/Rect", [])]
            field_type = str(field.get("/FT") or widget.get("/FT") or "")
            states: list[str] = []
            appearance = widget.get("/AP")
            if appearance:
                appearance = appearance.get_object()
                normal = appearance.get("/N")
                normal = normal.get_object() if hasattr(normal, "get_object") else normal
                if hasattr(normal, "keys"):
                    states = [str(value) for value in normal.keys()]
            result.append(
                {
                    "orden": len(result) + 1,
                    "nombre_pdf": name,
                    "tipo_pdf": field_type,
                    "pagina": page_number,
                    "rect": rect,
                    "estados": states,
                }
            )
    return result


def _text_fragments(reader: PdfReader) -> list[dict[str, Any]]:
    fragments: list[dict[str, Any]] = []
    for page_number, page in enumerate(reader.pages, 1):
        def visitor(text: str, cm: list[float], tm: list[float], font: Any, size: float) -> None:
            clean = " ".join(str(text).split())
            if not clean:
                return
            x, y = float(tm[4]), float(tm[5])
            width = max(float(size) * 0.48 * len(clean), float(size) * 2)
            fragments.append(
                {
                    "id": f"P{page_number}_T{len(fragments) + 1:04d}",
                    "pagina": page_number,
                    "texto": clean,
                    "x": round(x, 2),
                    "y": round(y, 2),
                    "ancho": round(width, 2),
                    "alto": round(float(size) * 1.25, 2),
                    "tamano": round(float(size), 2),
                }
            )

        page.extract_text(visitor_text=visitor)
    return fragments


def _safe_code(value: str, fallback: str) -> str:
    code = re.sub(r"[^A-Z0-9]+", "_", value.upper()).strip("_")
    return code[:60] or fallback


def _suggest_fields(fragments: list[dict[str, Any]]) -> list[dict[str, Any]]:
    suggestions: list[dict[str, Any]] = []
    used: set[str] = set()
    for fragment in fragments:
        text = fragment["texto"]
        page = int(fragment["pagina"])
        size = max(float(fragment["tamano"]), 8)
        char_width = max(float(fragment["ancho"]) / max(len(text), 1), size * 0.42)
        for match_index, match in enumerate(re.finditer(r"_{3,}", text), 1):
            label = text[: match.start()].strip(" :-")
            code = _safe_code(label, f"CAMPO_{len(suggestions) + 1:02d}")
            while code in used:
                code = f"{code}_{match_index}"
            used.add(code)
            x0 = float(fragment["x"]) + match.start() * char_width
            width = max((match.end() - match.start()) * char_width, 80)
            suggestions.append(
                {
                    "orden": len(suggestions) + 1,
                    "codigo": code,
                    "etiqueta": label or code.replace("_", " ").title(),
                    "tipo": "TEXTO",
                    "obligatorio": False,
                    "campo_pdf": code,
                    "pagina": page,
                    "rect": [round(x0, 2), round(float(fragment["y"]) - 2, 2),
                             round(x0 + width, 2), round(float(fragment["y"]) + size + 3, 2)],
                }
            )
    return suggestions


def analyze(input_pdf: Path) -> dict[str, Any]:
    reader = PdfReader(str(input_pdf))
    widgets = _widgets(reader)
    fragments = _text_fragments(reader)
    return {
        "sha256": hashlib.sha256(input_pdf.read_bytes()).hexdigest(),
        "paginas": len(reader.pages),
        "acroform": bool(reader.get_fields()),
        "campos_pdf": widgets,
        "campos_sugeridos": [] if widgets else _suggest_fields(fragments),
        "textos": fragments,
    }


def _draw_edits(target: canvas.Canvas, edits: list[dict[str, Any]]) -> None:
    for edit in edits:
        x = float(edit["x"])
        y = float(edit["y"])
        width = float(edit["ancho"])
        height = float(edit["alto"])
        size = max(float(edit.get("tamano", 10)), 6)
        target.setFillColor(white)
        target.rect(x - 1, y - 2, width + 2, height + 3, fill=1, stroke=0)
        target.setFillColor(black)
        target.setFont("Helvetica", size)
        target.drawString(x, y, str(edit["nuevo"]))


def _make_overlay(
    source: PdfReader,
    fields: list[dict[str, Any]],
    edits: list[dict[str, Any]],
    destination: Path,
) -> None:
    target = canvas.Canvas(str(destination), pagesize=(612, 792))
    for page_number, page in enumerate(source.pages, 1):
        width = float(page.mediabox.width)
        height = float(page.mediabox.height)
        target.setPageSize((width, height))
        _draw_edits(target, [item for item in edits if int(item["pagina"]) == page_number])
        for field in fields:
            if int(field["pagina"]) != page_number:
                continue
            x0, y0, x1, y1 = [float(value) for value in field["rect"]]
            name = str(field["campo_pdf"])
            if str(field["tipo"]).upper() == "CASILLA":
                target.acroForm.checkbox(
                    name=name, x=x0, y=y0, size=min(x1 - x0, y1 - y0),
                    buttonStyle="check", borderWidth=1,
                )
            else:
                target.acroForm.textfield(
                    name=name, x=x0, y=y0, width=x1 - x0, height=y1 - y0,
                    borderWidth=1, fontName="Helvetica", fontSize=9,
                )
        target.showPage()
    target.save()


def build(input_pdf: Path, config_path: Path, output_pdf: Path) -> dict[str, Any]:
    config = json.loads(config_path.read_text(encoding="utf-8"))
    source = PdfReader(str(input_pdf))
    fields = list(config.get("campos_nuevos") or [])
    edits = list(config.get("textos") or [])
    output_pdf.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="documentos-form-") as directory:
        overlay_path = Path(directory) / "overlay.pdf"
        _make_overlay(source, fields, edits, overlay_path)
        overlay = PdfReader(str(overlay_path))
        writer = PdfWriter()
        if fields and not source.get_fields():
            writer.clone_document_from_reader(overlay)
            for index, page in enumerate(writer.pages):
                page.merge_page(source.pages[index], over=False)
        else:
            writer.clone_document_from_reader(source)
            for index, page in enumerate(writer.pages):
                page.merge_page(overlay.pages[index], over=True)
        with output_pdf.open("wb") as stream:
            writer.write(stream)
    result = analyze(output_pdf)
    expected = {str(field["campo_pdf"]) for field in fields}
    canonical = {str(name) for name in (PdfReader(str(output_pdf)).get_fields() or {})}
    missing = sorted(expected - canonical)
    if missing:
        output_pdf.unlink(missing_ok=True)
        raise ValueError(f"No se crearon los campos AcroForm: {', '.join(missing)}")
    result["sha256_original"] = hashlib.sha256(input_pdf.read_bytes()).hexdigest()
    result["integridad_validada"] = True
    return result


def main() -> None:
    parser = argparse.ArgumentParser()
    subparsers = parser.add_subparsers(dest="operation", required=True)
    analyze_parser = subparsers.add_parser("analyze")
    analyze_parser.add_argument("input")
    analyze_parser.add_argument("output")
    build_parser = subparsers.add_parser("build")
    build_parser.add_argument("input")
    build_parser.add_argument("config")
    build_parser.add_argument("output")
    build_parser.add_argument("result")
    args = parser.parse_args()
    if args.operation == "analyze":
        result = analyze(Path(args.input))
        Path(args.output).write_text(json.dumps(result, ensure_ascii=False, indent=2), encoding="utf-8")
        return
    result = build(Path(args.input), Path(args.config), Path(args.output))
    Path(args.result).write_text(json.dumps(result, ensure_ascii=False, indent=2), encoding="utf-8")


if __name__ == "__main__":
    main()
