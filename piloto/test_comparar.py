"""Piloto de extremo a extremo con PDF inventados y un servicio simulado. Uso: python -m unittest"""
import contextlib
import csv
import io
import json
import os
import tempfile
import threading
import unittest
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path
from unittest.mock import patch

from reportlab.pdfgen import canvas

import comparar

CERTIFICADO = ["CERTIFICADO DE EXISTENCIA Y REPRESENTACIÓN LEGAL",
               "Fecha Expedición: 7 de marzo de 2026 Hora: 10:32:11", "NOMBRAMIENTOS",
               "REPRESENTANTE LEGAL"]
LINEA = "JUAN MUÑOZ PEÑA C.C. No. 10.203.040"
ADMIN = dict(cargo=1, numero="10203040", primer_apellido="MUÑOZ", segundo_apellido="PEÑA",
             primer_nombre="JUAN", segundo_nombre="", razon_social="", pagina=1, cita=LINEA)
DATOS = dict(corresponde=True, fecha_expedicion="2026-03-07",
             cita_fecha="Fecha Expedición: 7 de marzo de 2026", administradores=[ADMIN])


class Servicio(BaseHTTPRequestHandler):
    respuestas, peticiones = [], []

    def do_POST(self):
        self.peticiones.append(json.loads(self.rfile.read(int(self.headers["Content-Length"]))))
        razon, datos = self.respuestas.pop(0)
        cuerpo = json.dumps({
            "id": "msg_1", "type": "message", "role": "assistant", "model": "claude-opus-5-6",
            "content": [{"type": "text", "text": json.dumps(datos)}] if datos else [],
            "stop_reason": razon, "stop_sequence": None,
            "usage": {"input_tokens": 10000, "output_tokens": 1000}}).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(cuerpo)))
        self.end_headers()
        self.wfile.write(cuerpo)

    def log_message(self, *_):
        pass


class PilotoTest(unittest.TestCase):
    def setUp(self):
        temporal = tempfile.TemporaryDirectory()
        self.addCleanup(temporal.cleanup)
        self.carpeta = Path(temporal.name)
        (self.carpeta / "cerl").mkdir()

    def pdf(self, nombre, lineas):
        lienzo = canvas.Canvas(str(self.carpeta / "cerl" / nombre))
        lienzo.setFont("Courier", 8)
        for i, linea in enumerate(lineas):
            lienzo.drawString(20, 800 - 12 * i, linea)
        lienzo.save()

    def correr(self, *opciones):
        with contextlib.redirect_stdout(io.StringIO()):
            return comparar.main([str(self.carpeta), *opciones])

    def test_comparacion_completa(self):
        for nombre in ("a.pdf", "b.pdf", "c.pdf", "d.pdf"):
            self.pdf(nombre, [*CERTIFICADO, LINEA])
        self.correr("--preparar")
        with self.assertRaises(FileExistsError):
            self.correr("--preparar")
        planilla = self.carpeta / "esperado.csv"
        with self.assertRaises(SystemExit):
            self.correr()
        filas = [[f"cerl/{x}.pdf", "07/03/2026", 1, "10203040", "Muñoz", "Peña", "Juan", "", ""]
                 for x in "abcd"]
        with planilla.open("w", encoding="cp1252", newline="") as salida:
            csv.writer(salida, delimiter=";").writerows(
                [["archivo", "fecha_expedicion", *comparar.PERSONA], *filas])

        servidor = HTTPServer(("127.0.0.1", 0), Servicio)
        threading.Thread(target=servidor.serve_forever, daemon=True).start()
        self.addCleanup(servidor.server_close)
        self.addCleanup(servidor.shutdown)
        entorno = {"ANTHROPIC_BASE_URL": f"http://127.0.0.1:{servidor.server_port}",
                   "ANTHROPIC_API_KEY": "prueba", "NO_PROXY": "127.0.0.1"}
        inventado = DATOS | {"administradores": [ADMIN | {"numero": "99999999"}]}
        invertido = DATOS | {"administradores": [
            ADMIN | {"primer_apellido": "PEÑA", "segundo_apellido": "MUÑOZ"}]}
        Servicio.respuestas[:] = [("end_turn", DATOS), ("end_turn", inventado),
                                  ("end_turn", invertido), ("schema_enforcement_failed", None)]
        with patch.dict(os.environ, entorno):
            # Sin --enviar no sale ningún documento
            self.assertEqual(self.correr(), {"lector actual": {
                "correcto": 0, "a revisión": 0, "ERROR SIN AVISO": 4}})
            self.assertEqual(Servicio.peticiones, [])
            resumen = self.correr("--enviar")["claude-opus-5-6"]
            self.assertEqual(resumen, {"correcto": 1, "a revisión": 2, "ERROR SIN AVISO": 1})
            # Repetir reutiliza lo leído y solo reintenta el fallo
            Servicio.respuestas[:] = [("end_turn", DATOS)]
            self.assertEqual(self.correr("--enviar")["claude-opus-5-6"]["correcto"], 2)
        self.assertEqual(len(Servicio.peticiones), 5)
        peticion = Servicio.peticiones[0]
        self.assertEqual(peticion["output_config"]["effort"], "medium")
        self.assertEqual(peticion["output_config"]["format"]["type"], "json_schema")
        self.assertEqual(peticion["messages"][0]["content"][0]["type"], "document")

    def test_verificacion(self):
        texto = " ".join([*CERTIFICADO, LINEA])
        casos = ((DATOS, texto, 0), (DATOS, "", 1), (DATOS | {"corresponde": False}, texto, 1),
                 (DATOS | {"fecha_expedicion": "2026-03-08"}, texto, 1),
                 (DATOS | {"fecha_expedicion": None}, texto, 1),
                 (DATOS | {"cita_fecha": "17 de marzo de 2026"},
                  texto.replace("7 de marzo", "17 de marzo"), 1),
                 (DATOS | {"administradores": []}, texto, 0),
                 (DATOS | {"administradores": [ADMIN | {"cita": "otro texto"}]}, texto, 1),
                 (DATOS | {"administradores": [ADMIN | {"primer_nombre": "PEDRO"}]}, texto, 1))
        for datos, fuente, motivos in casos:
            with self.subTest(datos=datos):
                self.assertEqual(len(comparar.verificar(comparar.Extraccion(**datos), fuente)), motivos)

    def test_rechaza_carpeta_del_repositorio(self):
        with self.assertRaisesRegex(SystemExit, "fuera del repositorio"):
            comparar.main([str(comparar.AQUI)])


if __name__ == "__main__":
    unittest.main()
