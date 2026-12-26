# Generado desde el gestor de tablas (artifact 3ucuJmsbfbcnwRuZwWaZCq) el 2026-11-01.
# Es la única fuente del registro: hd_tabla_def() (R/hd_piezas.R) lo lee tal cual, sin nada guardado
# en S3 que se aplique encima. Para cambiar una tabla se edita este archivo.

hd_clases <- list(
  A = list(siempre = c("texto", "copiar_celda", "recorte", "encabezado_fijo", "sel_fila", "sel_rango", "sel_todos", "sel_grupo", "sel_persistente", "no_seleccionable", "contador", "sumador_sel", "sumador_vis", "subtotales", "ordenar", "buscar", "filtros", "agrupar", "expandir", "columnas_opc", "etiquetas", "insignias", "tachado", "provision", "adjuntos", "agregado", "acc_fila", "barra_acc", "modo_editar", "confirmar", "excel", "copiar_tsv", "crudos"),
       opcional = c("densidad", "casillas", "fichas", "nav_periodo", "carga_bloques", "semaforo", "detalle", "edicion_celda")),
  B = list(siempre = c("texto", "copiar_celda", "recorte", "encabezado_fijo", "sel_fila", "sel_rango", "sel_grupo", "sel_persistente", "no_seleccionable", "contador", "sumador_sel", "sumador_vis", "subtotales", "ordenar", "buscar", "filtros", "agrupar", "expandir", "etiquetas", "insignias", "tachado", "provision", "agregado", "acc_fila", "barra_acc", "confirmar", "detalle", "copiar_tsv"),
       opcional = c("densidad", "sel_todos", "fichas", "columnas_opc", "semaforo", "adjuntos", "modo_editar", "excel", "crudos")),
  C = list(siempre = c("texto", "copiar_celda", "multilinea", "encabezado_fijo", "contador", "ordenar", "buscar", "filtros", "nav_periodo", "carga_bloques", "insignias", "confirmar", "detalle", "excel", "copiar_tsv"),
       opcional = c("recorte", "densidad", "sel_fila", "sel_rango", "sel_todos", "sel_persistente", "limpiar_tras", "sumador_sel", "sumador_vis", "fichas", "columnas_opc", "tachado", "acc_fila", "barra_acc")),
  D = list(siempre = c("texto", "copiar_celda", "recorte", "encabezado_fijo", "contador", "ordenar", "buscar", "filtros", "insignias", "acc_fila", "confirmar", "detalle", "excel"),
       opcional = c("multilinea", "densidad", "sel_fila", "sel_rango", "casillas", "sel_todos", "sel_persistente", "fichas", "columnas_opc", "carga_bloques", "barra_acc", "copiar_tsv")),
  E = list(siempre = c("texto", "copiar_celda", "encabezado_fijo", "contador", "insignias", "confirmar", "copiar_tsv"),
       opcional = c("recorte", "multilinea", "columna_fija", "casillas", "sumador_vis", "subtotales", "fichas", "ordenar", "buscar", "acc_fila", "edicion_celda", "copiar_tabla", "opcion_fila", "casillas_columna")),
  F = list(siempre = c("texto", "recorte", "encabezado_fijo", "columna_fija", "subtotales", "fichas", "buscar", "filtros", "agrupar", "nav_periodo", "insignias", "tachado", "provision", "semaforo", "adjuntos", "acc_fila", "confirmar", "detalle", "excel"),
       opcional = c("copiar_celda", "densidad", "contador", "expandir", "etiquetas", "copiar_tsv", "tono_celda", "dinero_compacto", "accion_celda", "sangria", "sumas_columnas", "filas_resumen", "edicion_celda"))
)

hd_registro <- list(
  facturas_lupa = list(nombre = "Facturas (lupa del Calendario)", clase = "A", archivo = "search_module.R",
    agregar = c("nav_periodo"), quitar = character(),
    orden = list(campo = "Fecha", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = c("Quitar: Eliminar sin confirmación: En Vencidos Eliminar pide confirmar y en la lupa no; deben comportarse igual.", "Agregar: Columnas opcionales: faltan las opciones de agregar u ocultar columnas que tiene la tabla de \"Vencidos\"", "Agregar: Navegar por periodo: La lupa ya navega por mes desde el título (tira de 5 meses). Se conserva al migrarla al motor, cargando el mes elegido (inventario T03c, B5).")),
  vencidos = list(nombre = "Vencidos", clase = "A", archivo = "vencidos_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "Fecha", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  # T154 (Coordinador, 2026-12-07: added by the Ejecutor 3, Tablas has no
  # executor now): the maturity ladder by counterparty, a matrix like the
  # Flujo's, and the invoices behind one of its cells.
  escalera_vencimientos = list(nombre = "Vencidos · Escalera de vencimientos", clase = "F", archivo = "vencidos_module.R",
    agregar = character(), quitar = character(),
    notas = c("Una fila por cliente o proveedor; vencido por antigüedad (1–30, 31–60, 61–90, +90) y por vencer por semana y mes; una sección por moneda (nunca se suman), CxC y CxP agrupadas con su suma y la fila Neto (CxC − CxP). Montos compactos; el completo en la burbuja. Clic en una celda: sus facturas.")),
  escalera_facturas = list(nombre = "Facturas de una celda de la Escalera", clase = "A", archivo = "vencidos_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "ImporteVer", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  ic_detalle = list(nombre = "Facturas del par intercompany", clase = "A", archivo = "interco_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "Vence", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  mapa_ic = list(nombre = "Facturas del Mapa IC", clase = "A", archivo = "treasury_map_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "Vence", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  agenda_pagos = list(nombre = "Agenda de Hoy · Pagos", clase = "A", archivo = "pagar_hoy_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "Importe", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  agenda_cobros = list(nombre = "Agenda de Hoy · Cobros", clase = "A", archivo = "pagar_hoy_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "Importe", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  abono_parcial = list(nombre = "Abono parcial", clase = "A", archivo = "staging_browse_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "Vence", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  requisiciones = list(nombre = "Requisiciones", clase = "A", archivo = "requisiciones_module.R",
    agregar = c("fichas", "detalle", "nav_periodo"), quitar = c("modo_editar", "agrupar", "expandir", "sel_grupo", "agregado", "crudos"),
    notas = c("Agregar: Etapas del plan v2: Sin provisión, Provisionada, En pago, Pagada, En papelera: El plan cambió: ya no existen “Sin fecha”, “Poner fecha” ni “Cancelada”. Pagada sólo cuando el pago se confirma en Agenda de Hoy; la etapa se deduce al leer, nunca se guarda.", "Agregar: Fichas que filtran: Es el embudo: una ficha por etapa con su conteo, que filtra al tocarla. En Partidas viene como opcional; aquí debe ser siempre.", "Agregar: Abrir detalle: Doble clic o botón abre el panel de la requisición: datos, evidencia, comentarios e historial. Un clic sigue seleccionando.", "Agregar: Navegar por periodo: El comprador ve lo de su mes. Excepción: las que están Sin provisión aparecen siempre arriba, sin importar el mes.", "Agregar: Botón por fila “Crear provisión”: Sólo en filas Sin provisión y sólo con el permiso. Abre el formulario de provisión que ya existe, prellenado. No hay ningún botón para convertir en pago dentro de esta tabla.", "Agregar: Columnas: Folio, Título, Carpeta (insignia con su color), Proveedor, Empresa, Monto, Etapa (insignia), clip, comentarios: El monto es la cifra más firme (pago confirmado → item → provisión → estimado), nunca dos sumadas.", "Agregar: Contador de comentarios por fila con punto de no leídos: Los comentarios avisan en Panorama; la fila debe decir dónde hay algo nuevo.", "Agregar: Columna “Días sin provisión”, en tono neutro: Puede esperar meses porque la obra no empieza. Es información, no alarma: nada de rojo.", "Agregar: Miniatura de la primera imagen al pasar el mouse sobre el clip: Luis espera vistas previas en la tabla. Sólo imágenes ya recodificadas por el servidor; los PDF y Excel nunca se abren dentro de la app.", "Agregar: Barra de acciones: “Mover a carpeta…” y “Mandar a papelera”: Son las acciones en bloque de Requisiciones. Papelera pide confirmación y respeta el permiso de borrar.", "Quitar: Modo edición: Etiquetar o mover de fecha no aplica; lo que sí aplica ya está en la barra de acciones.", "Quitar: Secciones: No hay Cobros/Pagos: todo es por pagar. Las carpetas viven en el panel izquierdo, no como secciones.", "Quitar: Filas expandibles: Una requisición no tiene filas hijas; su detalle se abre en el panel.", "Quitar: Seleccionar un grupo: Sin grupos no hay qué seleccionar por grupo.", "Quitar: Marca “en Agenda”: La etapa “En pago” ya dice que llegó a Agenda.", "Quitar: Ver datos de origen: No viene de SAP; no hay datos de origen.", "Agregar: Etiquetas A/B/C (T138 F2): Las mismas tres de las facturas. Ponerlas avisa en Panorama y, tras 30 min, por correo de Notificaciones (F3).", "Agregar: Pagada se ve tachada y no se selecciona, pero su detalle sigue abriendo: Cumple la regla de pagadas tachadas (cosas creadas en HopDesk) sin perder comentarios ni evidencia.", "Agregar: Exportar a Excel neutraliza fórmulas: Una celda que empieza con =, +, - o @ lleva un apóstrofo delante. Los títulos y notas los escribe la gente; al abrir el Excel no deben ejecutarse.")),
  provisiones = list(nombre = "Selector de provisiones (Agregar evidencia)", clase = "A", archivo = "requisiciones_module.R",
    agregar = c("casillas", "nav_periodo"), quitar = c("provision", "acc_fila", "agrupar", "expandir", "agregado", "crudos", "excel", "etiquetas"),
    orden = list(campo = "fecha", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = c("Agregar: Ya no es un listado completo: es el selector de “Agregar evidencia a una provisión”: Plan v2: la pestaña Requisiciones no lista provisiones. Esta tabla sólo vive en esa ventana, para corregir provisiones que debieron ser requisiciones.", "Agregar: No muestra provisiones que ya tienen requisición; muestra la etapa como insignia: Así no se crean dos requisiciones para la misma provisión. Se ven Provisionada, En pago y Pagada, porque una ya pagada también puede necesitar evidencia.", "Agregar: Casillas: En una ventana de elegir, las casillas dejan claro qué se va a convertir.", "Agregar: Una sola acción: “Convertir en requisiciones (N)”, con selector de carpeta: Crea una requisición ligada por cada provisión marcada, como si se hubiera creado desde la pestaña.", "Agregar: Navegar por periodo: Buscar por mes, junto con la búsqueda y el filtro por empresa.", "Quitar: Marca de provisión: «Convertir provisión» la convierte en pago. Aquí sólo se convierte en requisición; mezclar las dos es justo el accidente que esta ventana corrige.", "Quitar: Acciones por fila: No hay acciones por fila; sólo se eligen y se convierten.", "Quitar: Secciones: Lista plana con búsqueda; es una ventana de elegir.", "Quitar: Filas expandibles: Sin grupos.", "Quitar: Marca “en Agenda”: La insignia de etapa ya lo dice.", "Quitar: Ver datos de origen: Las provisiones nacen en HopDesk; no hay origen SAP.", "Quitar: Exportar lo que ves: Es una ventana para elegir; exportar provisiones ya existe en Pasivos.", "Quitar: Etiquetas Urgente / Importante: No ayudan a elegir qué convertir.")),
  # 2026-12-18 (Luis): the Detalle view is gone -- Resumen with ▼▼ shows the
  # same rows, and takes Detalle's sel_todos and excel. Lost: the flat sort.
  detalle_dia_resumen = list(nombre = "Detalle del día · vista Resumen", clase = "B", archivo = "ledger_module.R",
    agregar = c("columnas_opc", "modo_editar", "crudos", "sel_todos", "excel"), quitar = character(),
    # Born sorted by amount, largest first (Luis, 2026-12-21): the groups by
    # their total, the invoices inside by theirs.
    orden = list(campo = "ImporteVer", dir = "desc"),
    notas = c("Agregar: Columnas opcionales: faltan las opciones de agregar u ocultar columnas que tiene la tabla de \"Vencidos\", como en las otras donde está esta misma propuesta; las que se necesitan son Documento, Origen y Venc. Original. Algunas ya tienen \"Origen\", la de vista del día detalle pero hay que convertirla a opcional, prendida por defaul. la de colapsae y expandir solo aplicarán en la de la lupa (Facturas) y la de detalle del día resumen (aquí) que es donde pueden haber agrupadas y expanderlas con un solo botón.", "Agregar: Modo edición: Resumen y Detalle son dos vistas del mismo día (decisión de Luis): deben tener las mismas acciones detrás de Editar (etiquetar, mover, restaurar, eliminar). Inventario T05, Dif6.", "Agregar: Ver datos de origen: Resumen y Detalle son dos vistas del mismo día: \"Ver datos SAP\" en las dos (inventario T05, P6).")),
  ic_saldos = list(nombre = "Saldos por empresa y contraparte", clase = "B", archivo = "interco_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "Total", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = c("Quitar: Seleccionar una fila abre el detalle: La selección se usa para navegar. Mejor un botón o doble clic para abrir el detalle (pieza Abrir detalle).")),
  descargar_pagos = list(nombre = "Descargar todos los pagos", clase = "B", archivo = "pagar_hoy_module.R",
    agregar = c("opcion_fila"), quitar = c("tachado"),
    orden = list(campo = "Importe", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  libro_banco = list(nombre = "Libro de Banco", clase = "C", archivo = "bancos_module.R",
    agregar = c("sel_todos"), quitar = character(),
    orden = list(campo = "FechaHora", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = c("Quitar: Clic en el espacio vacío borra la selección: Un clic sin querer fuera de las filas borra todo lo marcado.", "Agregar: Seleccionar todos: para poder quitar selección, también.")),
  historial_conf = list(nombre = "Historial de confirmaciones", clase = "C", archivo = "bancos_module.R",
    agregar = c("adjuntos"), quitar = character(),
    orden = list(campo = "ConfirmadoEl", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  papelera = list(nombre = "Papelera", clase = "C", archivo = "bancos_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "EliminadoEl", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  actividad = list(nombre = "Actividad y Bitácora Global", clase = "C", archivo = "audit_log_viewer_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "ts", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  archivos_pago = list(nombre = "Ver archivos de pago", clase = "C", archivo = "pagos_audit_viewer_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "ts", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  # T93: the preview of BajíoNet's report (R/bancos_respuesta.R, shown from
  # Archivos de pago): one row per payment, confirmar / omitir per row.
  respuesta_banco = list(nombre = "Reporte de BajíoNet", clase = "B", archivo = "bancos_respuesta.R",
    agregar = c("opcion_fila"), quitar = c("tachado"),
    notas = character()),
  bitacora_pronosticos = list(nombre = "Bitácora de descargas (pronósticos)", clase = "C", archivo = "forecasting_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "attempted_at", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  cola_correos = list(nombre = "Cola de correos", clase = "C", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  proveedores = list(nombre = "Proveedores · catálogo activo", clase = "D", archivo = "proveedores_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "nombre", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  proveedores_inactivos = list(nombre = "Proveedores · inactivos", clase = "D", archivo = "proveedores_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "nombre", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = c("Quitar: Seleccionar con clic: Las filas se marcan al hacer clic pero nada usa esa selección.")),
  empresas = list(nombre = "Empresas", clase = "D", archivo = "empresas_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "initials", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  usuarios = list(nombre = "Usuarios", clase = "D", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "nombre", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  clientes = list(nombre = "Clientes registrados", clase = "D", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "nombre", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  contactos = list(nombre = "Contactos activos", clase = "D", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "nombre", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  invitaciones = list(nombre = "Invitaciones pendientes", clase = "D", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "expira", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  # Actualizador FASE 2 (2026-12-23): los equipos activados del cliente, con
  # «Revocar», en la tarjeta «Actualizador local» de Usuarios.
  equipos_actualizador = list(nombre = "Equipos del actualizador", clase = "D", archivo = "actualizador.R",
    agregar = character(), quitar = character(),
    notas = character()),
  solicitudes = list(nombre = "Solicitudes pendientes", clase = "D", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "fecha", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  accesos_salto = list(nombre = "Accesos de salto", clase = "D", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "expira", dir = "asc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  cuentas_bloqueadas = list(nombre = "Cuentas bloqueadas", clase = "D", archivo = "tiers_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "bloqueado_el", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  bancos_cat = list(nombre = "Catálogo de bancos", clase = "D", archivo = "settings_cuentas.R",
    agregar = character(), quitar = character(),
    notas = character()),
  cuentas_empresa = list(nombre = "Cuentas de empresa", clase = "D", archivo = "settings_cuentas.R",
    agregar = character(), quitar = character(),
    notas = character()),
  cuentas_bancos = list(nombre = "Cuentas (pestaña Bancos)", clase = "D", archivo = "bancos_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  bp_sap = list(nombre = "Business Partners SAP", clase = "D", archivo = "settings_bp.R",
    agregar = character(), quitar = character(),
    notas = character()),
  escaner_ic = list(nombre = "Escáner IC", clase = "D", archivo = "settings_hub.R",
    agregar = character(), quitar = character(),
    notas = character()),
  mercado_inhabiles = list(nombre = "Calendario de mercado (staff)", clase = "D", archivo = "settings_mercado.R",
    agregar = character(), quitar = character(),
    notas = character()),
  mercado_series = list(nombre = "Series de mercado (staff)", clase = "D", archivo = "settings_mercado_series.R",
    agregar = character(), quitar = character(),
    notas = character()),
  multifirma_propuestas = list(nombre = "Propuestas de multifirma", clase = "D", archivo = "settings_multifirma.R",
    agregar = character(), quitar = character(),
    notas = c("Agregar: La más reciente arriba (el módulo manda las filas así). Agregar: Selección de una fila y botones Firmar / Rechazar debajo, como Series de mercado: firmar abre su propio paso (contraseña escrita en ese momento o huella), nunca un botón por fila.")),
  multifirma_intervenciones = list(nombre = "Intervenciones de HopDesk en la multifirma (tarjeta del cliente)", clase = "D", archivo = "settings_multifirma.R",
    agregar = character(), quitar = c("copiar_celda", "excel"),
    notas = c("Agregar: La más reciente arriba (el módulo manda las filas así). Agregar: Selección de una fila y el botón Objetar debajo, solo para los firmantes (como Propuestas de multifirma); nunca un botón por fila.")),
  multifirma_intervenciones_staff = list(nombre = "Intervenciones de multifirma (Niveles › Solicitudes, staff)", clase = "D", archivo = "multifirma_intervencion_staff.R",
    agregar = character(), quitar = c("copiar_celda", "excel"),
    notas = c("Agregar: La más reciente arriba (el módulo manda las filas así). Agregar: Selección de una fila y los botones debajo según el rol: el nivel principal Autorizar / Negar / Revocar / Reanudar / Formato firmado; quien tiene can_apply_multifirma_intervencion Aplicar y Subir solicitud del representante legal. Nunca un botón por fila; autorizar y aplicar abren su propio paso de firma.")),
  asesor_contexto = list(nombre = "Asesor: notas de contexto (Ajustes)", clase = "D", archivo = "settings_asesor_contexto.R",
    agregar = character(), quitar = character(),
    notas = character()),
  # The client's authorized person for the advisor's exports (at most two
  # rows; E2_asesor_exportacion_paso0.md §1). Personal data (name, email,
  # phone): no export and no cell copy.
  asesor_autorizados = list(nombre = "Asesor: persona autorizada (Ajustes)", clase = "D", archivo = "settings_asesor_contexto.R",
    agregar = character(), quitar = c("copiar_celda", "excel"),
    notas = character()),
  # The advisor's conversation log (Usuarios › Bitácora del asesor): no
  # export and no cell copy -- a copy goes through the screen's own signed
  # path (E2 paso 0 §3.3).
  asesor_bitacora_indice = list(nombre = "Asesor: bitácora de conversaciones (Usuarios)", clase = "D", archivo = "asesor_bitacora_visor.R",
    agregar = character(), quitar = c("copiar_celda", "excel"),
    notas = character()),
  # The advisor's signed export requests (Usuarios › Exportaciones del
  # asesor): the authorized person's name and e-mail, so no export and no
  # cell copy.
  asesor_exportaciones = list(nombre = "Asesor: solicitudes de exportación (Usuarios)", clase = "D", archivo = "asesor_exportaciones_pantalla.R",
    agregar = character(), quitar = c("copiar_celda", "excel"),
    notas = character()),
  lista_pasivos = list(nombre = "Lista de pasivos", clase = "D", archivo = "pasivos_list_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  papelera_pasivos = list(nombre = "Papelera de pasivos", clase = "D", archivo = "pasivos_list_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "borrado_el", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = c("Agregar: Pasivos borrados, con todas sus provisiones: se recuperan con ↶, tal como estaban (Luis, T18).")),
  pronostico_metodos = list(nombre = "Métodos de pronóstico", clase = "D", archivo = "forecasting_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  pronostico_subs = list(nombre = "Suscripciones de pronóstico", clase = "D", archivo = "forecasting_module.R",
    agregar = character(), quitar = character(),
    notas = c("Quitar: Seleccionar una fila abre el editor: Al marcar una fila se abre la ventana de edición de inmediato.")),
  # T68: "De quién recibo avisos" (Panorama, the ⚙ of "Lo que ha pasado"): people x kinds of notice,
  # yes/no cells (casillas_columna) with the column and group boxes, grouped by tier or job title.
  avisos_de = list(nombre = "De quién recibo avisos (Panorama)", clase = "E", archivo = "panorama_module.R",
    agregar = c("casillas_columna", "expandir", "buscar"), quitar = c("copiar_celda", "copiar_tsv"),
    notas = character()),
  avisos_publicados = list(nombre = "Avisos publicados (Panorama › Publicar)", clase = "D", archivo = "panorama_publicar_module.R",
    agregar = character(), quitar = character(),
    orden = list(campo = "creado", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  # T95c: everything the user could see in Panorama, one month at a time; "Volver a mostrar" (reactivar) on discarded rows.
  avisos_historial = list(nombre = "Todo el historial (Panorama)", clase = "C", archivo = "panorama_historial_module.R",
    agregar = c("acc_fila"), quitar = character(),
    orden = list(campo = "cuando", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = character()),
  importar_txt = list(nombre = "Importar TXT (vista previa)", clase = "E", archivo = "bancos_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  reasignar = list(nombre = "Reasignar cuenta", clase = "E", archivo = "bancos_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  eliminar_mov = list(nombre = "Eliminar movimientos (confirmación)", clase = "E", archivo = "bancos_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  revision_excel_prov = list(nombre = "Revisión del Excel de proveedores", clase = "E", archivo = "proveedores_module.R",
    agregar = c("columnas_opc"), quitar = character(),
    notas = character()),
  datos_sap = list(nombre = "Datos crudos de SAP", clase = "E", archivo = "search_module.R · ledger_module.R",
    agregar = c("excel", "filtros"), quitar = character(),
    notas = character()),
  amortizacion = list(nombre = "Amortización del asistente", clase = "E", archivo = "pasivos_wizard_module.R",
    agregar = c("columnas_opc", "excel"), quitar = character(),
    notas = c("Agregar: Columnas opcionales y Excel: Luis compara la tabla contra el contrato del cliente (T109).")),
  provisiones_asistente = list(nombre = "Provisiones del asistente", clase = "E", archivo = "pasivos_wizard_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  conflictos_pasivo = list(nombre = "Conflictos al editar un pasivo", clase = "E", archivo = "pasivos_edit_confirm_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  sincro_preview = list(nombre = "Sincro de agenda", clase = "E", archivo = "settings_sincro.R",
    agregar = character(), quitar = character(),
    notas = character()),
  ic_registro = list(nombre = "Registro IC guardado", clase = "E", archivo = "settings_hub.R",
    agregar = character(), quitar = character(),
    notas = character()),
  evidencia_excel = list(nombre = "Evidencia · tabla pegada de Excel", clase = "E", archivo = "requisiciones_module.R",
    agregar = c("recorte", "copiar_tabla"), quitar = c("insignias"),
    notas = c("Quitar: Editar en la celda: El plan no permite editar la tabla pegada; si está mal, se quita y se pega otra.", "Quitar: Acciones por fila: No hay acciones por fila.", "Quitar: Insignias: Los datos pegados no traen tipo, empresa ni estado.", "Agregar: Recorte con “…”: Las celdas pegadas pueden ser largas; recortar y mostrar el texto completo al pasar el mouse. En Vista previa viene como opcional; aquí debe ser siempre.", "Agregar: Interruptor “La primera fila es encabezado”: Se detecta solo, pero quien pega lo corrige. El encabezado queda fijo al desplazarse.", "Agregar: Montos a la derecha sólo si toda la columna es numérica; nada se reinterpreta: No convertir 01/02 en fecha ni quitar ceros a la izquierda: se muestra el texto tal como se pegó.", "Agregar: Sólo texto tabulado, nunca HTML; al copiar, fórmulas neutralizadas: Cada celda se escapa. Al copiar a Excel, la que empieza con =, +, - o @ lleva un apóstrofo delante.", "Agregar: Aviso de recorte: “Se pegaron 340 filas; se guardaron 200”: El límite es 200 × 20 por tabla y 10 tablas por requisición; nunca debe recortarse en silencio.", "Agregar: Título por tabla y botón para quitarla (a papelera): Con hasta 10 tablas por requisición hay que saber cuál es cuál.", "Agregar: Copiar tabla: Vista previa no tiene selección de filas, así que hace falta copiar toda la tabla de vuelta a Excel de un clic.", "Agregar: El contador dice el tamaño: “200 filas × 8 columnas”: Basta con decir qué tan grande es; no hace falta sumar.")),
  pasivos_tabla = list(nombre = "Pasivos · Tabla", clase = "F", archivo = "pasivos_table_module.R",
    agregar = character(), quitar = character(),
    notas = character()),
  flujo_caja = list(nombre = "Flujo de caja (vista previa)", clase = "F", archivo = "cashflow_preview_module.R",
    agregar = character(), quitar = c("excel"),
    notas = c("Quitar: Excel: El Flujo exporta a Word, PDF y Excel con su propio exportador (build_cashflow_export_data), el mismo de siempre; el Excel del motor sería otro distinto (T17c, resp. 6).")),
  # T17b (Luis, P4; coordinator 2026-11-04: here, not on the design page):
  # the provisions behind one cell of Pasivos · Tabla that adds up several.
  # T78: Pasivos · Costo de la deuda. One row per liability, in sections by
  # currency and group; and the next 12 months' debt service by month. The
  # code is in pasivos_deuda.R; archivo is the tab's module (the sub-tab is
  # in pasivos_table_module.R), which HD_PESTANA_ARCHIVOS maps to Pasivos:
  # with another name a tier with its own tabs would never get the data.
  deuda_pasivos = list(nombre = "Pasivos · Costo de la deuda", clase = "D", archivo = "pasivos_table_module.R",
    agregar = c("agrupar"), quitar = character(),
    orden = list(campo = "Saldo", dir = "desc"),   # ORDENES_omision.md (2026-12-21)
    notas = c("Agregar: Secciones por moneda y por grupo (Financiamientos / Tarjetas): nunca se suman monedas.")),
  servicio_deuda = list(nombre = "Pasivos · Servicio de la deuda (12 meses)", clase = "F", archivo = "pasivos_table_module.R",
    agregar = character(), quitar = c("excel"),
    notas = c("Las mismas piezas que el Flujo (columna fija, sumas por columna, montos compactos); Capital e Interés por moneda, la fila de la moneda es el total.")),
  provisiones_celda = list(nombre = "Provisiones de una celda (Pasivos)", clase = "E", archivo = "pasivos_table_module.R",
    agregar = character(), quitar = character(),
    notas = c("Agregar: Lista de lo que suma una celda: Fecha, Pasivo, Importe y Estado; cada fila con su ✎ (abre la provisión) y su «Convertir provisión» o ↩, los mismos de la tabla."))
)

# Decisiones de diseño que no son piezas:
#  - Formato de selección: el del Detalle del día (vista Detalle) es la referencia, y en segundo lugar el de Facturas (lupa). El del Laboratorio de esta página sigue ese formato: fila azul clara con barra a la izquierda, limpio y fácil de ver.
#  - Un clic selecciona la fila sin seleccionar texto. Arrastrar selecciona texto sin tocar la selección. Vencidos hoy sombrea texto al seleccionar, y eso se elimina.
#  - Mayús + clic marca el rango entre la última fila tocada y la nueva, sin dejar texto sombreado.
#  - La burbuja de Vencidos (valor completo y un ícono de copiar, a los 350 ms) va en todas las clases menos la rejilla, donde es opcional.
#  - ¿Con qué se construye el motor? Motor propio
#  - ¿Qué hace un clic en una fila? Clic selecciona, arrastrar copia
#  - ¿Cómo se copia? Las dos
#  - Facturas (lupa) y Vencidos: ¿qué tan iguales? Idénticas
#  - Detalle del día: ¿cómo se ven sus dos vistas? Resumen y Detalle, ambas como tabla
#  - ¿Dónde vive el sumador? Barra al pie de la tabla. Nota: que permita quitar selección, siempre fija, jamás puede tapar el final de la tabla. nunca, eso ya había pasado una vez antes hace mucho. sino se puede hacer 100% confiable hazlo burbuja flotante que me deje moverla (y se auto-ajuste a estar dentro de la pantalla).
#  - ¿Páginas o desplazamiento? Según la clase
#  - ¿Qué pasa con la selección después de una acción? Se conserva. Nota: recuerda que quiero que al realizar una acción no quiero que la tabla me mande hasta arriba otra vez, quiero quedarme donde estoy.
#  - ¿Qué pide confirmación? Eliminar y lo que va en bloque
#  - ¿Cómo se ven las filas ya pagadas o confirmadas? Visibles, tachadas y bloqueadas. Nota: solo cuando hablamos de cosas creadas dentro de Hopdesk, todo lo que venga de algún ERP debe ser eliminado desde el ERP.
#  - ¿Las preferencias de cada tabla se recuerdan? Por usuario, en el servidor
#  - ¿Dónde va “Exportar a Excel”? En todas menos Vista previa
#  - ¿Altura de fila? Compacta y normal, a elección. Nota: deja estándar un alto de fila mucho más bajo que el actual, ahorita solo puedo ver como 5 cosas a la vez y es demasiado poco, si se puede hay que agregar en Ajustes ese tema de visibilidad.
#  - ¿Qué clase usan Requisiciones y Provisiones? Partidas. Nota: pero sí es una tabla más compleja porque seguramente va a contener botones o hasta vistas previas.
#  - Tabla pegada de Excel en la evidencia Clase Vista previa
#  - ¿Pasivos y Flujo de caja comparten clase? Sí, Rejilla temporal. Nota: sí, pasivos tiene funciones muy específicas muy importantes, todas necesitan quedarse. puede mejorar el diseño, por otro lado.
#  - ¿Por dónde empezamos? Partidas
