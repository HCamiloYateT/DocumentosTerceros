from __future__ import annotations

import hashlib
import hmac
import json
import os
import re
import secrets
import subprocess
import threading
import time
import zipfile
from email import policy
from email.parser import BytesParser
from pathlib import Path
from typing import Any

from fastapi import APIRouter, Header, HTTPException, Request
from fastapi.concurrency import run_in_threadpool
from fastapi.responses import FileResponse
from pydantic import BaseModel
from pypdf import PdfReader, PdfWriter
from pypdf.generic import ArrayObject, DecodedStreamObject, NameObject

from .pdf_forms import fill_pdf, resolve_template


REQUEST_PATTERN = re.compile(r"^SOL-[0-9]{4}-[0-9]{6}$")
DATA_PATH = Path(os.environ.get("DOCUMENTOS_DATA_PATH", Path(__file__).parents[2] / "APP" / "data")).resolve()
RSCRIPT = os.environ.get("DOCUMENTOS_RSCRIPT", "Rscript")
BRIDGE_PATH = Path(__file__).with_name("otp_bridge.R")
DOCUMENT_READER_PATH = Path(__file__).with_name("document_reader.R")
OTP_TTL_SECONDS = 5 * 60
OTP_RESEND_SECONDS = 60
OTP_MAX_ATTEMPTS = 5
OTP_MAX_SENDS_HOUR = 5
SESSION_TTL_SECONDS = 15 * 60
PBKDF2_ITERATIONS = 200_000
LOCK = threading.RLock()

router = APIRouter(prefix="/api")


class OtpRequest(BaseModel):
    solicitud: str


class OtpVerification(BaseModel):
    solicitud: str
    codigo: str


class FormSubmission(BaseModel):
    respuestas: dict[str, Any]


class FinalSubmission(BaseModel):
    firma: list[list[dict[str, float]]]
    aceptacion: bool


class BridgeError(RuntimeError):
    def __init__(self, code: str):
        super().__init__(code)
        self.code = code


def _request_code(value: str) -> str:
    code = str(value).strip().upper()
    if not REQUEST_PATTERN.fullmatch(code):
        raise HTTPException(status_code=400, detail="La solicitud indicada no es válida.")
    return code


def _form_code(value: str) -> str:
    code = str(value).strip().upper()
    if not re.fullmatch(r"FORM_[A-Z0-9_]+", code):
        raise HTTPException(status_code=400, detail="El formulario indicado no es válido.")
    return code


def _access_dir(code: str) -> Path:
    base = (DATA_PATH / "solicitudes").resolve()
    target = (base / code / "acceso").resolve()
    try:
        target.relative_to(base)
    except ValueError as error:
        raise HTTPException(status_code=400, detail="La solicitud indicada no es válida.") from error
    return target


def _atomic_json(path: Path, data: dict[str, Any]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_name(f".{path.name}.{secrets.token_hex(8)}.tmp")
    descriptor = os.open(temporary, os.O_WRONLY | os.O_CREAT | os.O_EXCL, 0o600)
    try:
        with os.fdopen(descriptor, "w", encoding="utf-8") as stream:
            json.dump(data, stream, ensure_ascii=False, separators=(",", ":"))
            stream.flush()
            os.fsync(stream.fileno())
        os.replace(temporary, path)
    finally:
        if temporary.exists():
            temporary.unlink()


def _read_json(path: Path) -> dict[str, Any]:
    if not path.is_file():
        return {}
    try:
        with path.open("r", encoding="utf-8") as stream:
            data = json.load(stream)
    except (OSError, json.JSONDecodeError) as error:
        raise HTTPException(status_code=503, detail="No fue posible validar el acceso.") from error
    if not isinstance(data, dict):
        raise HTTPException(status_code=503, detail="No fue posible validar el acceso.")
    return data


def _audit(code: str, event: str) -> None:
    path = _access_dir(code) / "auditoria.jsonl"
    path.parent.mkdir(parents=True, exist_ok=True)
    descriptor = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_APPEND, 0o600)
    record = json.dumps(
        {"evento": event, "registrado_en": int(time.time())},
        ensure_ascii=False,
        separators=(",", ":"),
    )
    with os.fdopen(descriptor, "a", encoding="utf-8") as stream:
        stream.write(record + "\n")


def _run_bridge(operation: str, *fields: str) -> dict[str, Any] | None:
    values = [operation, *(str(field) for field in fields)]
    if any("\n" in value or "\r" in value for value in values):
        raise BridgeError("INVALID_INPUT")
    try:
        result = subprocess.run(
            [RSCRIPT, str(BRIDGE_PATH)],
            input="\n".join(values) + "\n",
            text=True,
            capture_output=True,
            timeout=30,
            check=False,
            env=os.environ.copy(),
        )
    except (OSError, subprocess.TimeoutExpired) as error:
        raise BridgeError("BRIDGE_UNAVAILABLE") from error

    lines = result.stdout.splitlines()
    if result.returncode != 0:
        code = lines[1] if len(lines) >= 2 and lines[0] == "ERROR" else "BRIDGE_ERROR"
        raise BridgeError(code)
    if not lines:
        raise BridgeError("BRIDGE_ERROR")
    if lines[0] == "OK":
        return None
    if lines[0] == "JSON" and len(lines) >= 2:
        try:
            payload = json.loads(lines[1])
        except json.JSONDecodeError as error:
            raise BridgeError("BRIDGE_ERROR") from error
        if isinstance(payload, dict):
            return payload
    raise BridgeError("BRIDGE_ERROR")


def _run_document_reader(code: str, requirement: str, path: Path, *mode: str) -> dict[str, Any]:
    try:
        result = subprocess.run(
            [RSCRIPT, str(DOCUMENT_READER_PATH), code, requirement, str(path), *mode],
            text=True, capture_output=True, timeout=90, check=False, env=os.environ.copy(),
        )
    except (OSError, subprocess.TimeoutExpired) as error:
        raise HTTPException(status_code=503, detail="No fue posible leer el documento.") from error
    lines = result.stdout.splitlines()
    if result.returncode != 0:
        detail = lines[2] if len(lines) >= 3 and lines[0] == "ERROR" else "No fue posible leer el documento."
        raise HTTPException(status_code=422, detail=detail)
    if len(lines) < 2 or lines[0] != "JSON":
        raise HTTPException(status_code=503, detail="El lector no devolvió un resultado válido.")
    try:
        payload = json.loads(lines[1])
    except json.JSONDecodeError as error:
        raise HTTPException(status_code=503, detail="El lector no devolvió un resultado válido.") from error
    if not isinstance(payload, dict):
        raise HTTPException(status_code=503, detail="El lector no devolvió un resultado válido.")
    return payload


def _safe_temporary(code: str, suffix: str) -> Path:
    directory = (DATA_PATH / "temporales" / code).resolve()
    directory.mkdir(parents=True, exist_ok=True)
    path = (directory / f"{secrets.token_hex(16)}{suffix}").resolve()
    try:
        path.relative_to(directory)
    except ValueError as error:
        raise HTTPException(status_code=400, detail="La ruta temporal no es válida.") from error
    return path


async def _save_pdf_upload(request: Request, destination: Path) -> None:
    content_type = request.headers.get("content-type", "")
    if not content_type.lower().startswith("multipart/form-data"):
        raise HTTPException(status_code=400, detail="La carga del documento no es válida.")
    length = int(request.headers.get("content-length", "0") or 0)
    if length > 16 * 1024 * 1024:
        raise HTTPException(status_code=413, detail="El PDF supera el límite de 15 MB.")
    body = await request.body()
    message = BytesParser(policy=policy.default).parsebytes(
        f"Content-Type: {content_type}\r\nMIME-Version: 1.0\r\n\r\n".encode("ascii") + body
    )
    part = next(
        (item for item in message.iter_parts() if item.get_param("name", header="content-disposition") == "archivo"),
        None,
    )
    if part is None:
        raise HTTPException(status_code=400, detail="No se recibió el archivo PDF.")
    content = part.get_payload(decode=True) or b""
    if len(content) > 15 * 1024 * 1024:
        raise HTTPException(status_code=413, detail="El PDF supera el límite de 15 MB.")
    if not content.startswith(b"%PDF-"):
        raise HTTPException(status_code=400, detail="El archivo adjunto no es un PDF válido.")
    destination.write_bytes(content)


def _signature_commands(strokes: list[list[dict[str, float]]]) -> bytes:
    if not strokes or sum(len(stroke) for stroke in strokes) < 2:
        raise HTTPException(status_code=400, detail="Registre la firma antes de enviar la solicitud.")
    if len(strokes) > 100 or sum(len(stroke) for stroke in strokes) > 10_000:
        raise HTTPException(status_code=413, detail="La firma supera el tamaño permitido.")
    commands = ["q", "1.4 w", "0.09 0.13 0.16 RG", "1 J", "1 j"]
    for stroke in strokes:
        if not stroke:
            continue
        points: list[tuple[float, float]] = []
        for point in stroke:
            try:
                x, y = float(point["x"]), float(point["y"])
            except (KeyError, TypeError, ValueError) as error:
                raise HTTPException(status_code=400, detail="La firma no es válida.") from error
            if not 0 <= x <= 1 or not 0 <= y <= 1:
                raise HTTPException(status_code=400, detail="La firma no es válida.")
            points.append((330 + x * 215, 493 + (1 - y) * 39))
        if len(points) == 1:
            points.append((points[0][0] + 0.1, points[0][1] + 0.1))
        commands.append(f"{points[0][0]:.2f} {points[0][1]:.2f} m")
        commands.extend(f"{x:.2f} {y:.2f} l" for x, y in points[1:])
        commands.append("S")
    commands.extend(["Q", ""])
    return "\n".join(commands).encode("ascii")


def _sign_forms(code: str, strokes: list[list[dict[str, float]]]) -> None:
    request_dir = (DATA_PATH / "solicitudes" / code / "formularios").resolve()
    commands = _signature_commands(strokes)
    # Una solicitud puede no incluir formularios; el puente valida los obligatorios al finalizar
    for source in request_dir.glob("FORM_*/formulario.pdf"):
        output = source.with_name("formulario_firmado.pdf")
        reader = PdfReader(str(source))
        writer = PdfWriter()
        writer.clone_document_from_reader(reader)
        page = writer.pages[-1]
        stream = DecodedStreamObject()
        stream.set_data(commands)
        reference = writer._add_object(stream)
        existing = page.get(NameObject("/Contents"))
        if existing is None:
            page[NameObject("/Contents")] = reference
        elif isinstance(existing, ArrayObject):
            existing.append(reference)
        else:
            page[NameObject("/Contents")] = ArrayObject([existing, reference])
        temporary = output.with_name(f".{output.name}.{secrets.token_hex(8)}.tmp")
        try:
            with temporary.open("wb") as stream_file:
                writer.write(stream_file)
            os.replace(temporary, output)
        finally:
            temporary.unlink(missing_ok=True)
    signature_path = request_dir.parent / "firmas" / "firma.json"
    _atomic_json(signature_path, {"trazos": strokes, "registrada_en": int(time.time())})


def _package_request(code: str) -> Path:
    request_dir = (DATA_PATH / "solicitudes" / code).resolve()
    files: list[tuple[Path, str]] = []
    documents_dir = request_dir / "documentos"
    if documents_dir.is_dir():
        for requirement in sorted(documents_dir.glob("DOC_*")):
            versions = sorted(path for path in requirement.glob("v[0-9][0-9][0-9]") if path.is_dir())
            if not versions:
                continue
            for name in ("documento.pdf", "resumen.xlsx"):
                path = versions[-1] / name
                if path.is_file():
                    files.append((path, f"{requirement.name}/{name}"))
    forms_dir = request_dir / "formularios"
    if forms_dir.is_dir():
        for form in sorted(forms_dir.glob("FORM_*/formulario_firmado.pdf")):
            files.append((form, f"{form.parent.name}/formulario_firmado.pdf"))
    if not files:
        raise HTTPException(status_code=400, detail="No hay archivos disponibles para guardar.")
    output_dir = request_dir / "entregas"
    output_dir.mkdir(parents=True, exist_ok=True)
    output = output_dir / f"expediente_{code}.zip"
    temporary = output.with_name(f".{output.name}.{secrets.token_hex(8)}.tmp")
    try:
        with zipfile.ZipFile(temporary, "w", compression=zipfile.ZIP_DEFLATED) as bundle:
            for path, archive_name in files:
                bundle.write(path, archive_name)
        os.replace(temporary, output)
    finally:
        temporary.unlink(missing_ok=True)
    return output


def _bridge_http(error: BridgeError) -> HTTPException:
    if error.code == "REQUEST_NOT_AVAILABLE":
        return HTTPException(status_code=404, detail="La solicitud no está disponible.")
    if error.code == "REQUEST_COMPLETED":
        return HTTPException(
            status_code=410,
            detail="Esta solicitud ya fue finalizada. Gracias por completar el proceso.",
        )
    if error.code == "EMAIL_FAILED":
        return HTTPException(status_code=503, detail="No fue posible enviar el código de verificación.")
    if error.code == "FORM_NOT_AVAILABLE":
        return HTTPException(status_code=404, detail="El formulario no está disponible para esta solicitud.")
    return HTTPException(status_code=503, detail="No fue posible validar la solicitud.")


def _hash_code(code: str, salt: str) -> str:
    return hashlib.pbkdf2_hmac(
        "sha256",
        code.encode("utf-8"),
        bytes.fromhex(salt),
        PBKDF2_ITERATIONS,
    ).hex()


def _otp_state(code: str) -> tuple[Path, dict[str, Any]]:
    path = _access_dir(code) / "otp.json"
    return path, _read_json(path)


def _retry_after(state: dict[str, Any], now: int) -> int:
    resend = int(state.get("reenvio_despues", 0) or 0)
    return max(resend - now, 0)


def _clean_history(state: dict[str, Any], now: int) -> list[int]:
    history = state.get("envios", [])
    if not isinstance(history, list):
        history = []
    return [int(value) for value in history if isinstance(value, (int, float)) and int(value) > now - 3600]


def _session_path(code: str, token: str) -> Path:
    digest = hashlib.sha256(token.encode("utf-8")).hexdigest()
    return _access_dir(code) / "sesiones" / f"{digest}.json"


def _clean_sessions(code: str, now: int) -> None:
    directory = _access_dir(code) / "sesiones"
    if not directory.is_dir():
        return
    for path in directory.glob("*.json"):
        data = _read_json(path)
        if int(data.get("expira_en", 0) or 0) <= now:
            path.unlink(missing_ok=True)


def _invalidate_access(code: str) -> None:
    directory = _access_dir(code) / "sesiones"
    if directory.is_dir():
        for path in directory.glob("*.json"):
            path.unlink(missing_ok=True)
    otp_path, state = _otp_state(code)
    state.pop("codigo_hash", None)
    state.pop("sal", None)
    state["finalizado_en"] = int(time.time())
    _atomic_json(otp_path, state)


def _new_session(code: str, now: int) -> str:
    token = secrets.token_urlsafe(32)
    _clean_sessions(code, now)
    _atomic_json(
        _session_path(code, token),
        {"solicitud": code, "creada_en": now, "expira_en": now + SESSION_TTL_SECONDS},
    )
    return token


def _require_session(authorization: str | None, code: str) -> None:
    access_state = _read_json(_access_dir(code) / "otp.json")
    if access_state.get("finalizado_en"):
        raise HTTPException(
            status_code=410,
            detail="Esta solicitud ya fue finalizada. Gracias por completar el proceso.",
        )
    if not authorization or not authorization.startswith("Bearer "):
        raise HTTPException(status_code=401, detail="La sesión no es válida.")
    token = authorization[7:].strip()
    if not token:
        raise HTTPException(status_code=401, detail="La sesión no es válida.")
    path = _session_path(code, token)
    with LOCK:
        session = _read_json(path)
        now = int(time.time())
        if session.get("solicitud") != code or int(session.get("expira_en", 0) or 0) <= now:
            path.unlink(missing_ok=True)
            _audit(code, "SESION_RECHAZADA")
            raise HTTPException(status_code=401, detail="La sesión venció. Solicite un nuevo código.")


@router.post("/acceso/otp/solicitar")
def request_otp(data: OtpRequest) -> dict[str, Any]:
    code = _request_code(data.solicitud)
    now = int(time.time())
    with LOCK:
        path, state = _otp_state(code)
        history = _clean_history(state, now)
        wait = _retry_after(state, now)
        if wait > 0:
            raise HTTPException(
                status_code=429,
                detail="Espere antes de solicitar un nuevo código.",
                headers={"Retry-After": str(wait)},
            )
        if len(history) >= OTP_MAX_SENDS_HOUR:
            wait = max(history[0] + 3600 - now, 1)
            raise HTTPException(
                status_code=429,
                detail="Se alcanzó el límite de códigos enviados. Intente más tarde.",
                headers={"Retry-After": str(wait)},
            )

        otp = f"{secrets.randbelow(1_000_000):06d}"
        try:
            _run_bridge("otp_send", code, otp, str(OTP_TTL_SECONDS // 60))
        except BridgeError as error:
            raise _bridge_http(error) from error

        salt = secrets.token_hex(16)
        history.append(now)
        state = {
            "sal": salt,
            "codigo_hash": _hash_code(otp, salt),
            "emitido_en": now,
            "expira_en": now + OTP_TTL_SECONDS,
            "reenvio_despues": now + OTP_RESEND_SECONDS,
            "intentos_restantes": OTP_MAX_ATTEMPTS,
            "envios": history,
        }
        _atomic_json(path, state)
        _audit(code, "OTP_ENVIADO")

    return {
        "message": "Código enviado al correo registrado.",
        "retry_after_seconds": OTP_RESEND_SECONDS,
    }


@router.post("/acceso/otp/verificar")
def verify_otp(data: OtpVerification) -> dict[str, Any]:
    code = _request_code(data.solicitud)
    otp = str(data.codigo).strip()
    if not re.fullmatch(r"[0-9]{6}", otp):
        raise HTTPException(status_code=400, detail="Ingrese el código de seis dígitos.")

    now = int(time.time())
    with LOCK:
        path, state = _otp_state(code)
        if not state.get("codigo_hash") or not state.get("sal"):
            raise HTTPException(status_code=400, detail="Solicite un nuevo código de verificación.")
        if int(state.get("expira_en", 0) or 0) <= now:
            state.pop("codigo_hash", None)
            state.pop("sal", None)
            _atomic_json(path, state)
            _audit(code, "OTP_VENCIDO")
            raise HTTPException(status_code=400, detail="El código venció. Solicite uno nuevo.")

        attempts = int(state.get("intentos_restantes", 0) or 0)
        if attempts <= 0:
            raise HTTPException(status_code=429, detail="El código fue bloqueado. Solicite uno nuevo.")

        expected = str(state["codigo_hash"])
        received = _hash_code(otp, str(state["sal"]))
        if not hmac.compare_digest(received, expected):
            state["intentos_restantes"] = attempts - 1
            _atomic_json(path, state)
            _audit(code, "OTP_INCORRECTO")
            message = "Código incorrecto."
            if attempts - 1 <= 0:
                message = "El código fue bloqueado. Solicite uno nuevo."
            raise HTTPException(status_code=400, detail=message)

        try:
            _run_bridge("request", code)
        except BridgeError as error:
            raise _bridge_http(error) from error

        state.pop("codigo_hash", None)
        state.pop("sal", None)
        state["verificado_en"] = now
        _atomic_json(path, state)
        token = _new_session(code, now)
        _audit(code, "OTP_VERIFICADO")

    return {"session_token": token, "expires_in_seconds": SESSION_TTL_SECONDS}


@router.get("/solicitudes/{codigo}")
def request_detail(codigo: str, authorization: str | None = Header(default=None)) -> dict[str, Any]:
    code = _request_code(codigo)
    _require_session(authorization, code)
    try:
        payload = _run_bridge("request", code)
    except BridgeError as error:
        raise _bridge_http(error) from error
    if payload is None:
        raise HTTPException(status_code=503, detail="No fue posible consultar la solicitud.")
    return payload


@router.get("/solicitudes/{codigo}/formularios/{formulario}")
def form_detail(
    codigo: str,
    formulario: str,
    authorization: str | None = Header(default=None),
) -> dict[str, Any]:
    code = _request_code(codigo)
    form_code = _form_code(formulario)
    _require_session(authorization, code)
    try:
        payload = _run_bridge("form", code, form_code)
    except BridgeError as error:
        raise _bridge_http(error) from error
    if payload is None:
        raise HTTPException(status_code=503, detail="No fue posible consultar el formulario.")
    return payload


@router.get("/solicitudes/{codigo}/formularios/{formulario}/plantilla")
def form_template(
    codigo: str,
    formulario: str,
    authorization: str | None = Header(default=None),
) -> FileResponse:
    code = _request_code(codigo)
    form_code = _form_code(formulario)
    _require_session(authorization, code)
    try:
        payload = _run_bridge("form", code, form_code)
        if payload is None:
            raise BridgeError("FORM_NOT_AVAILABLE")
        path = resolve_template(DATA_PATH, str(payload["formulario"]["archivo"]))
    except (BridgeError, FileNotFoundError, KeyError, ValueError) as error:
        if isinstance(error, BridgeError):
            raise _bridge_http(error) from error
        raise HTTPException(status_code=404, detail="El PDF del formulario no está disponible.") from error
    return FileResponse(path, media_type="application/pdf", filename=path.name)


@router.post("/solicitudes/{codigo}/formularios/{formulario}")
def save_form(
    codigo: str,
    formulario: str,
    data: FormSubmission,
    authorization: str | None = Header(default=None),
) -> dict[str, Any]:
    code = _request_code(codigo)
    form_code = _form_code(formulario)
    _require_session(authorization, code)
    serialized = json.dumps(data.respuestas, ensure_ascii=False, separators=(",", ":"))
    if len(serialized.encode("utf-8")) > 100_000:
        raise HTTPException(status_code=413, detail="Las respuestas superan el tamaño permitido.")
    output = DATA_PATH / "solicitudes" / code / "formularios" / form_code / "formulario_nuevo.pdf"
    try:
        detail = _run_bridge("form", code, form_code)
        request = _run_bridge("request", code)
        if detail is None or request is None:
            raise BridgeError("FORM_NOT_AVAILABLE")
        template = resolve_template(DATA_PATH, str(detail["formulario"]["archivo"]))
        fill_pdf(template, output, detail["formulario"], data.respuestas, request["tercero"])
        payload = _run_bridge("form_save", code, form_code, serialized)
    except BridgeError as error:
        output.unlink(missing_ok=True)
        if error.code == "FORM_INVALID":
            raise HTTPException(status_code=400, detail="Revise los campos obligatorios del formulario.") from error
        raise _bridge_http(error) from error
    except (FileNotFoundError, KeyError, ValueError, OSError) as error:
        output.unlink(missing_ok=True)
        raise HTTPException(status_code=503, detail="No fue posible generar el PDF diligenciado.") from error
    _audit(code, f"FORMULARIO_GUARDADO:{form_code}")
    return payload or {"message": "Formulario guardado correctamente."}


async def _read_document(
    code: str, requirement: str, request: Request, authorization: str | None, *mode: str
) -> dict[str, Any]:
    if requirement not in {"DOC_RUT", "DOC_CERL"}:
        raise HTTPException(status_code=404, detail="El requisito documental no está disponible.")
    # Las operaciones bloqueantes van a otro hilo para no congelar el portal
    await run_in_threadpool(_require_session, authorization, code)
    temporary = _safe_temporary(code, ".pdf")
    try:
        await _save_pdf_upload(request, temporary)
        return await run_in_threadpool(_run_document_reader, code, requirement, temporary, *mode)
    finally:
        temporary.unlink(missing_ok=True)


@router.post("/solicitudes/{codigo}/requisitos/{requisito}/validar")
async def validate_document(
    codigo: str,
    requisito: str,
    request: Request,
    authorization: str | None = Header(default=None),
) -> dict[str, Any]:
    code = _request_code(codigo)
    return await _read_document(code, requisito.strip().upper(), request, authorization, "VALIDAR")


@router.post("/solicitudes/{codigo}/requisitos/{requisito}/archivo")
async def save_document(
    codigo: str,
    requisito: str,
    request: Request,
    authorization: str | None = Header(default=None),
) -> dict[str, Any]:
    code = _request_code(codigo)
    requirement = requisito.strip().upper()
    # Se vuelve a validar al guardar: el servidor no confía en la validación previa del navegador
    payload = await _read_document(code, requirement, request, authorization)
    _audit(code, f"DOCUMENTO_GUARDADO:{requirement}")
    return payload


@router.post("/solicitudes/{codigo}/finalizar")
def finalize_request(
    codigo: str,
    data: FinalSubmission,
    authorization: str | None = Header(default=None),
) -> dict[str, Any]:
    code = _request_code(codigo)
    _require_session(authorization, code)
    if not data.aceptacion:
        raise HTTPException(status_code=400, detail="Confirme la declaración antes de enviar la solicitud.")
    _sign_forms(code, data.firma)
    _package_request(code)
    try:
        payload = _run_bridge("finalize", code)
    except BridgeError as error:
        if error.code == "REQUEST_INCOMPLETE":
            raise HTTPException(status_code=400, detail="Complete todos los requisitos antes de enviar.") from error
        if error.code == "EMAIL_FAILED":
            raise HTTPException(status_code=503, detail="No fue posible enviar el expediente por correo.") from error
        raise _bridge_http(error) from error
    with LOCK:
        _invalidate_access(code)
    _audit(code, "SOLICITUD_FINALIZADA")
    return payload or {"message": "Documentación enviada correctamente para revisión."}

