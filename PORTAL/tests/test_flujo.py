"""Flujo portal-RDS con datos temporales y sin correo. Uso: python -m unittest tests/test_flujo.py"""
import asyncio
import os
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest.mock import patch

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
            "modules/formularios/00_Funciones.R")) source(file.path(.ruta_app, "misc", f))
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


class FlujoTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        resultado = r(SEMILLA)
        assert resultado.returncode == 0, resultado.stderr
        cls.rut = Path(DATOS.name) / "rut.pdf"
        lienzo = canvas.Canvas(str(cls.rut))
        lienzo.setFont("Courier", 8)
        for i, linea in enumerate(RUT):
            lienzo.drawString(20, 800 - 12 * i, linea)
        lienzo.save()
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
