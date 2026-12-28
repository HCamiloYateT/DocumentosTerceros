"""Flujo portal-RDS con datos temporales y sin correo. Uso: python -m unittest tests/test_flujo.py"""
import asyncio
import io
import os
import subprocess
import sys
import tempfile
import time
import unittest
from datetime import datetime, timedelta
from pathlib import Path
from unittest.mock import patch
from zoneinfo import ZoneInfo

RAIZ = Path(__file__).resolve().parents[2]
DATOS = tempfile.TemporaryDirectory(prefix="documentos-prueba-")
os.environ["DOCUMENTOS_DATA_PATH"] = DATOS.name
sys.path.insert(0, str(RAIZ / "PORTAL"))

from fastapi.testclient import TestClient  # noqa: E402
from reportlab.pdfgen import canvas  # noqa: E402

from app import otp  # noqa: E402
from app.main import app  # noqa: E402

CARGA = f"""
suppressMessages(library(dplyr)); .ruta_app <- "{RAIZ.as_posix()}/APP"
for (f in c("config/00_config.R", "datos/00_contratos.R", "datos/01_persistencia.R",
            "datos/02_comunicaciones.R", "modules/formularios/00_Constantes.R",
            "modules/formularios/00_Funciones.R", "modules/solicitudes/00_Constantes.R",
            "modules/solicitudes/00_Funciones.R")) source(file.path(.ruta_app, "misc", f))
"""
SEMILLA = """
InicializarPersistenciaDocumentos(); InicializarCatalogoFormularios()
for (req in list(c("DOC_RUT", "FORM_HABEAS"), "DOC_RUT", "FORM_HABEAS")) {
  t <- CrearTercero(list(TipoPersona = "NATURAL", TipoIdentificacion = "CC",
    NumeroIdentificacion = "1", NombreRazonSocial = "Ñandú", NombreContacto = "Ñandú",
    CorreoContacto = "t@example.com", TipoTercero = "PROVEEDOR", Pais = "CO"), "U")
  RegistrarEnvioSolicitud(CrearSolicitud(t, "VINCULACION", "U", req), "U")
}
"""
AMBAS, SOLO_RUT, SOLO_FORM = (f"SOL-{time.strftime('%Y')}-00000{i}" for i in (1, 2, 3))
RESPUESTAS = {f"FINALIDAD_{i:02d}": "SI" for i in range(1, 11)}
RUT = ["98. Representacion", "REPRS LEGAL PRIN 1 8", "100. Tipo de documento",
       "Cedula de Ciudadania 1 3  1 0 2 0 3 0 4 0", "104. Primer apellido", "PEREZ     GOMEZ     JUAN"]


def r(codigo):
    return subprocess.run(["Rscript", "-e", CARGA + codigo], capture_output=True, text=True)


def pdf(lineas):
    salida = io.BytesIO()
    lienzo = canvas.Canvas(salida)
    lienzo.setFont("Courier", 8)
    for i, linea in enumerate(lineas):
        lienzo.drawString(20, 800 - 12 * i, linea)
    lienzo.save()
    return salida.getvalue()


class FlujoTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        resultado = r(SEMILLA)
        assert resultado.returncode == 0, resultado.stderr
        cls.rut = Path(DATOS.name) / "rut.pdf"
        cls.rut.write_bytes(pdf(RUT))
        cls.cliente = TestClient(app)

    def enviar(self, codigo, ruta, **datos):
        sesion = otp._new_session(codigo, int(time.time()))
        return self.cliente.post(f"/api/solicitudes/{codigo}/{ruta}",
                                 headers={"Authorization": f"Bearer {sesion}"}, **datos)

    def cargar_rut(self, codigo):
        archivo = {"archivo": ("rut.pdf", self.rut.read_bytes(), "application/pdf")}
        return self.enviar(codigo, "requisitos/DOC_RUT/archivo", files=archivo)

    def guardar_formulario(self, codigo, **cambios):
        return self.enviar(codigo, "formularios/FORM_HABEAS", json={"respuestas": RESPUESTAS | cambios})

    def test_formulario_primero_y_reenvio_invalido(self):
        self.assertEqual(self.guardar_formulario(AMBAS).status_code, 200)
        respuesta = self.cargar_rut(AMBAS)
        self.assertEqual(respuesta.status_code, 200, respuesta.text)
        avance = r(f'cat(subset(ListarSolicitudes(), CodigoSolicitud == "{AMBAS}")$PorcentajeCompletitud)')
        self.assertEqual(avance.stdout, "100")
        pdf = Path(DATOS.name, "solicitudes", AMBAS, "formularios", "FORM_HABEAS", "formulario.pdf")
        original = pdf.read_bytes()
        self.assertEqual(self.guardar_formulario(AMBAS, FINALIDAD_01="NO").status_code, 400)
        self.assertEqual(pdf.read_bytes(), original)

    def test_solicitud_sin_formulario(self):
        respuesta = self.cargar_rut(SOLO_RUT)
        self.assertEqual(respuesta.status_code, 200, respuesta.text)
        otp._sign_forms(SOLO_RUT, [[{"x": 0.1, "y": 0.5}, {"x": 0.9, "y": 0.5}]])
        self.assertTrue(otp._package_request(SOLO_RUT).is_file())

    def test_fallo_libera_bloqueo(self):
        with patch.object(otp, "fill_pdf"):
            self.assertEqual(self.guardar_formulario(SOLO_FORM).status_code, 400)
        self.assertEqual(self.guardar_formulario(SOLO_FORM).status_code, 200)

    def test_validacion_previa_no_guarda(self):
        ruta = "requisitos/DOC_RUT/validar"
        valido = {"archivo": ("rut.pdf", self.rut.read_bytes(), "application/pdf")}
        respuesta = self.enviar(SOLO_FORM, ruta, files=valido)
        self.assertEqual((respuesta.status_code, respuesta.json()["administradores"]), (200, 1))
        ajeno = Path(DATOS.name) / "ajeno.pdf"
        lienzo = canvas.Canvas(str(ajeno))
        lienzo.drawString(20, 800, "Factura")
        lienzo.save()
        invalido = {"archivo": ("ajeno.pdf", ajeno.read_bytes(), "application/pdf")}
        self.assertEqual(self.enviar(SOLO_FORM, ruta, files=invalido).status_code, 422)
        documentos = Path(DATOS.name, "solicitudes", SOLO_FORM, "documentos")
        self.assertEqual(list(documentos.rglob("*.pdf")), [])

    def test_rut_sin_representantes_solo_persona_natural(self):
        casillas = "24. Tipo de contribuyente     25. Tipo de documento"
        casos = (("Persona natural o sucesión ilíquida  2", 200), ("Persona jurídica  1", 422))
        for tipo, estado in casos:
            ruta = Path(DATOS.name) / "tipo.pdf"
            lienzo = canvas.Canvas(str(ruta))
            lienzo.setFont("Courier", 8)
            lienzo.drawString(20, 800, casillas)
            lienzo.drawString(20, 788, tipo)
            lienzo.save()
            archivo = {"archivo": ("rut.pdf", ruta.read_bytes(), "application/pdf")}
            respuesta = self.enviar(SOLO_RUT, "requisitos/DOC_RUT/archivo", files=archivo)
            self.assertEqual(respuesta.status_code, estado, respuesta.text)
        detalle = otp._run_bridge("request", SOLO_RUT)
        self.assertEqual(detalle["requisitos"][0]["administradores"], 0)
        self.assertTrue(otp._package_request(SOLO_RUT).is_file())

    def test_identidad_y_vigencia(self):
        codigo = r("""
          t <- ListarTerceros()$CodigoTercero[1]
          s <- CrearSolicitud(t, "VINCULACION", "U", c("DOC_RUT", "DOC_CERL"),
                              c(DOC_RUT = 30, DOC_CERL = 60))
          RegistrarEnvioSolicitud(s, "U"); cat(s)""").stdout.strip()
        hoy = datetime.now(ZoneInfo("America/Bogota")).date()
        meses = ("enero febrero marzo abril mayo junio julio agosto septiembre octubre noviembre "
                 "diciembre").split()
        largo = lambda f: f"{f.day} de {meses[f.month - 1]} de {f.year}"  # noqa: E731
        rut = lambda dias: RUT + [  # noqa: E731
            f"Fecha generación documento PDF: {hoy - timedelta(dias):%d-%m-%Y} 05:33:49PM"]
        cerl = lambda fecha: [  # noqa: E731
            "CÁMARA DE COMERCIO DE BOGOTÁ", "CERTIFICADO DE EXISTENCIA Y REPRESENTACIÓN LEGAL",
            f"Fecha Expedición: {fecha} Hora: 10:32:11", "NOMBRAMIENTOS",
            "REPRESENTANTE LEGAL", "PEREZ GOMEZ JUAN C.C. No. 10203040"]
        d60, d61 = hoy - timedelta(60), hoy - timedelta(61)
        casos = (
            ("DOC_RUT", rut(0), ""), ("DOC_RUT", rut(30), ""),
            ("DOC_RUT", rut(31), "(hace 31 días). Se aceptan máximo 30."),
            ("DOC_RUT", rut(-1), "posterior a hoy"), ("DOC_RUT", RUT, "No se encontró la fecha"),
            ("DOC_RUT", cerl(largo(hoy)), "no corresponde a un RUT"),
            ("DOC_CERL", rut(0), "no corresponde a un certificado"),
            ("DOC_CERL", cerl(largo(d60)), ""), ("DOC_CERL", cerl(f"{d60:%Y/%m/%d} -"), ""),
            ("DOC_CERL", cerl(f"{d60:%d/%m/%Y} -"), ""),
            ("DOC_CERL", cerl(largo(d61)), "Se aceptan máximo 60."))
        for requisito, lineas, error in casos:
            with self.subTest(requisito=requisito, error=error, lineas=lineas[-1]):
                archivo = {"archivo": ("d.pdf", pdf(lineas), "application/pdf")}
                respuesta = self.enviar(codigo, f"requisitos/{requisito}/validar", files=archivo)
                self.assertEqual(respuesta.status_code, 422 if error else 200, respuesta.text)
                self.assertIn(error, respuesta.text)
        requisitos = otp._run_bridge("request", codigo)["requisitos"]
        self.assertEqual([x["vigencia_dias"] for x in requisitos], [30, 60])

    def test_vigencias_del_formulario_y_del_excel(self):
        resultado = r("""
          x <- .sol_datos_individuales(list(doc_DOC_RUT = TRUE, vig_DOC_RUT = 45,
                                            doc_DOC_CERL = FALSE, doc_FORM_HABEAS = TRUE))
          excel <- function(texto) .sol_fila_masiva(data.frame(Documentos = texto), 1L)
          stopifnot(
            identical(x$documentos, c("DOC_RUT", "FORM_HABEAS")),
            identical(x$vigencias, c(DOC_RUT = 45L)),
            all.equal(excel("RUT:0|CERL|HABEAS")$vigencias, c(DOC_RUT = 0, DOC_CERL = 30)),
            is.na(excel("RUT:abc")$vigencias)
          )""")
        self.assertEqual(resultado.returncode, 0, resultado.stderr)

    def test_campos_del_tercero(self):
        resultado = r("""
          ok <- function(x) all(vapply(x, isTRUE, logical(1)))
          mal <- function(x) all(vapply(x, is.character, logical(1)))
          doc <- function(tipo, ...) lapply(c(...), function(x) .sol_valida_documento(tipo, x))
          stopifnot(
            .sol_dv("800197268") == "4",
            ok(doc("NIT", "800197268", "800.197.268-4", " 900123456 ", "1020304050")),
            mal(doc("NIT", "", "800197268-5", "8001972684", "12345", "90012345A", "000000000")),
            ok(doc("CC", "10203040", "1.020.304.050")), mal(doc("CC", "9020304050", "1234", "ABC")),
            ok(doc("CE", "123456")), mal(doc("CE", "12A456")),
            ok(doc("PASAPORTE", "ab123456")), mal(doc("PASAPORTE", "ABCDEF", "AB 12$3456")),
            mal(doc("", "123456")),
            .for_nombre_visible("AUTORIZACIÓN DE DATOS – CLIENTES") == "Autorización de datos – clientes",
            .for_nombre_visible("RUT") == "RUT", .for_nombre_visible("Carta SARLAFT") == "Carta SARLAFT",
            ok(lapply(c("a.b+c@empresa.com.co", "A@B.CO"), .sol_valida_correo)),
            mal(lapply(c("", "a@b", "a@b.c,", "a..b@c.co", "a b@c.co", "a@b.co;c@d.co", "a@-b.co"),
                       .sol_valida_correo)),
            ok(lapply(c("", "3001234567", "+57 300 123-4567", "+1 (305) 555 0123"),
                      .sol_valida_celular)),
            mal(lapply(c("300123456", "6011234567", "+57 6011234567", "300123456a"),
                       .sol_valida_celular))
          )
          fila <- function(...) .sol_fila_masiva(utils::modifyList(data.frame(
            Nombre = "A", TipoDocumento = "NIT", NumeroDocumento = 900000000, Correo = "a@b.co",
            Celular = 3001234567, Documentos = "HABEAS", VigenciaDias = 7), list(...)), 1L)
          x <- fila(); y <- fila(NumeroDocumento = "900000000-4")
          stopifnot(x$numero_documento == "900000000", x$celular == "3001234567",
                    !any(.sol_validar(x)), any(.sol_validar(y)))
          # Un NIT guardado antes con su dígito unido sigue contando como el mismo tercero
          t <- .sol_datos_tercero(x); t$NumeroIdentificacion <- paste0("900000000", .sol_dv("900000000"))
          CrearSolicitud(CrearTercero(t, "U"), "VINCULACION", "U", "FORM_HABEAS")
          stopifnot(!is.null(.sol_solicitudes_nit(x)))""")
        self.assertEqual(resultado.returncode, 0, resultado.stderr)

    def test_nit_repetido_requiere_confirmacion(self):
        resultado = r("""
          ConstruirEnlaceSolicitud <- function(...) "https://x"
          .sol_render_correo <- function(...) list(); .sol_qr_data_uri <- function(...) ""
          filas <- data.frame(Nombre = "A", TipoDocumento = "NIT", Correo = "a@b.co",
            NumeroDocumento = c("800197268", "800197268-4", "ABC", "900123456"),
            Documentos = "HABEAS", VigenciaDias = 7)
          x <- .sol_fila_masiva(filas, 1L)
          falla <- function(datos) inherits(try(.sol_crear(datos, "U"), silent = TRUE), "try-error")
          stopifnot(!falla(x), falla(x))
          lote <- .sol_marcar_nit_repetidos(filas)
          stopifnot(identical(lote$repetidos, "800197268"),
                    identical(lote$datos$RepetirNIT, c(TRUE, FALSE, FALSE, FALSE)))
          y <- .sol_fila_masiva(lote$datos, 1L); y$correo <- "otro@b.co"
          aviso <- .sol_aviso_nit(y, .sol_solicitudes_nit(y))
          stopifnot(grepl("cambiará de a@b.co a otro@b.co", aviso), !falla(y),
                    falla(.sol_fila_masiva(lote$datos, 2L)), nrow(.sol_solicitudes_nit(y)) == 2L,
                    sum(ListarTerceros()$NumeroIdentificacion == "800197268") == 1L,
                    subset(ListarTerceros(), NumeroIdentificacion == "800197268")$CorreoContacto ==
                      "otro@b.co")""")
        self.assertEqual(resultado.returncode, 0, resultado.stderr)

    def test_indice_anterior_sin_vigencia(self):
        indice = Path(DATOS.name) / "indices" / "requisitos.rds"
        contenido = indice.read_bytes()
        try:
            r(f'x <- readRDS("{indice}"); x$VigenciaDias <- NULL; saveRDS(x, "{indice}")')
            self.assertEqual(self.cargar_rut(AMBAS).status_code, 200)
            indice.write_bytes(contenido)
            r(f'x <- readRDS("{indice}"); x$VigenciaDias <- NULL; saveRDS(x, "{indice}")')
            self.assertIsNone(otp._run_bridge("request", AMBAS)["requisitos"][0]["vigencia_dias"])
        finally:
            indice.write_bytes(contenido)

    def test_lectura_no_ocupa_el_ciclo_de_eventos(self):
        def lector(*_):
            with self.assertRaises(RuntimeError):
                asyncio.get_running_loop()
            return {}

        with patch.object(otp, "_run_document_reader", side_effect=lector) as simulado:
            self.assertEqual(self.cargar_rut(SOLO_FORM).status_code, 200)
        simulado.assert_called_once()

    def test_inicio_no_borra_expedientes(self):
        version = Path(DATOS.name) / "schema_version.rds"
        contenido = version.read_bytes()
        version.unlink()
        try:
            self.assertNotEqual(r("InicializarPersistenciaDocumentos()").returncode, 0)
        finally:
            version.write_bytes(contenido)
        self.assertTrue(Path(DATOS.name, "solicitudes", AMBAS).is_dir())
        self.assertEqual(r("InicializarPersistenciaDocumentos()").returncode, 0)


if __name__ == "__main__":
    unittest.main()
