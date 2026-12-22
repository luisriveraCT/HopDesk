# =============================================================================
# tests/helpers/publicar_urgente_fixture_app.R
# Urgente y «Ver más» (Luis 2026-12-22): the Publicar-with-images fixture
# (real Panorama over the in-memory S3) plus, with invented data:
#   - an Urgente published by the user who looks at the page (luis), so the
#     author's own view is the one under test;
#   - a comunicado from someone else with a long text that the feed cuts.
# =============================================================================
app <- source(file.path(normalizePath(".", winslash = "/"), "tests/helpers/publicar_imagenes_fixture_app.R"))$value
local({
  urg <- panorama_publicacion("urgente", "Corte de luz a las 15:00",
                              "Guarden su trabajo antes de las 15:00; el servicio vuelve a las 16:00.",
                              niveles = niveles_cliente())$aviso
  suppressMessages(avisos_agregar(CID, urg, por = "luis"))
  largo <- paste("A partir de enero los pagos a proveedores se programan los martes y jueves.",
                 "Las solicitudes que lleguen después de las 12:00 pasan al siguiente día de pago.",
                 "Los pagos urgentes siguen con autorización de dirección y se piden por Requisiciones.",
                 "FIN DEL TEXTO COMPLETO.")
  suppressMessages(avisos_agregar(CID, list(tipo = "publicado", clase = "comunicado", titulo = "Cambio en el calendario de pagos",
                                            cuerpo = largo, niveles = niveles_cliente()), por = "ana"))
})
app
