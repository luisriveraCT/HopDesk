<!--
Guía de uso de HopDesk para el asesor con IA (herramienta ayuda_hopdesk).
- Una sección por pestaña: el título es el identificador de la pestaña
  (PAN, CAL, ...) o "general".
- {{clave}} se cambia por tr("clave") al leer la guía, así que los nombres de
  pestañas y botones siguen al diccionario. Lo que la app escribe sin
  diccionario va entre comillas, tal cual.
- Nunca lleva datos de clientes: ni nombres de empresas, personas o bancos,
  ni montos, ni RFC. El repositorio es público.
- Se compara con la app real en dev antes de cada cambio.
-->

## general

HopDesk muestra la tesorería del grupo: lo que se cobra y se paga, los bancos, los pasivos y el flujo de caja. Lo que ves depende de tu nivel y de tus permisos. Si no encuentras una pestaña o un botón, puede que tu nivel no lo tenga: pídeselo al administrador de tu empresa.

**La barra de arriba.** El botón ☰ ({{comun.menu.abrir}}) abre el menú con todas tus pestañas. Ahí también están {{comun.movil.notas_mes}}, el asesor, tu usuario y {{comun.app.salir}}. En el teléfono, el ☰ solo trae las pestañas que elegiste para el teléfono, y lo demás (incluidos {{comun.movil.notas_mes}} y el asesor) está en «⋯». Junto al ☰ se lee el nombre de la pestaña en la que estás. Si el ☰ muestra un número, son facturas vencidas recientes (ver {{comun.app.pestana.vencidos}}).

**La barra de controles.** Aparece en todas las pestañas menos {{panorama.pestana}}, {{comun.app.pestana.reporte}}, {{comun.app.pestana.usuarios}} y {{comun.app.pestana.empresas}}. De izquierda a derecha:
- las empresas del grupo, como botones con sus iniciales: elige cuáles ver;
- el mes y la moneda;
- el filtro de intercompañía: {{comun.app.ic.sin}} (quita las operaciones entre empresas del grupo), {{comun.app.ic.con}} (las incluye) o {{comun.app.ic.solo}} (solo esas);
- los botones {{comun.app.boton.exportar}}, {{comun.app.boton.actualizar_erp}} (vuelve a leer los datos del ERP y de Bancos), {{comun.app.boton.buscar_facturas}} (la lupa), {{comun.app.boton.configuracion}} (el engrane) y {{comun.app.boton.agregar}}.

En el teléfono, los botones de acción quedan detrás de «⋯» ({{comun.movil.mas_acciones}}).

**Agregar un cobro, un pago o un abono a mano.** Pulsa {{comun.app.boton.agregar}} y elige {{comun.app.entrada.cobro}}, {{comun.app.entrada.pago}} o {{comun.app.entrada.abono}}. Hace falta el permiso «{{permisos.can_register_payments}}».

**Configuración.** El engrane abre {{tablas.ajustes.hub.titulo}}. En {{tablas.ajustes.hub.modulos}} están {{tablas.ajustes.hub.intercompany}}, {{tablas.ajustes.hub.business_partners}}, {{tablas.ajustes.hub.cuentas}} y {{tablas.ajustes.hub.politicas}}. Con su permiso aparece {{tablas.ajustes.hub.sincronizacion}}. En {{tablas.ajustes.hub.mi_cuenta}} puedes registrar {{cuentas.passkey.boton}} para entrar con tu huella, si tu empresa lo tiene encendido.

**Notas y el asesor: los paneles laterales.**
- {{comun.movil.notas_mes}} se abre a la izquierda y el asesor a la derecha, cada uno desde su opción del ☰ (en el teléfono, desde «⋯»). En la laptop pueden estar los dos abiertos; en el teléfono, uno a la vez y a todo el ancho.
- Para hacer un panel más ancho o más angosto, arrastra su orilla interior.
- {{comun.panel.ocultar}} lo esconde y deja dos burbujas abajo a la derecha: el ícono lo vuelve a abrir y la «×» lo cierra.
- {{comun.panel.cerrar}} lo cierra sin dejar nada.
- En el {{comun.app.pestana.calendario}}, el botón {{comun.calendario.notas}} de la cabecera abre y cierra Notas.

## PAN

{{panorama.pestana}} es la pantalla de inicio y todos la ven. Muestra el saludo y el estado de los datos de SAP, el {{panorama.clima.titulo}}, lo que vence hoy, tus avisos y lo que publica tu equipo.

**Ir del resumen a la pantalla de trabajo.** Las tarjetas de la columna de hoy son botones. {{panorama.hoy.por_cobrar}} y {{panorama.hoy.por_pagar}} abren el {{comun.app.pestana.calendario}} en cobros o en pagos. {{panorama.hoy.programado}} abre la {{comun.app.pestana.agenda}}. La tarjeta de pasivos próximos abre {{comun.app.pestana.pasivos}}.

**Datos de SAP viejos.** Si aparece la franja {{panorama.sap.viejo_titulo}}, pulsa {{panorama.sap.refrescar}}.

**Atender tus avisos** (el feed {{panorama.feed.titulo}}):
- filtra con los chips de arriba ({{panorama.feed.chip.todo}}, por ejemplo);
- en una solicitud pendiente, pulsa {{panorama.solicitudes.hecho}} cuando la termines;
- la «×» quita un aviso de tu vista; puedes deshacerlo en el momento;
- {{panorama.bloques.marcar_visto}} y {{panorama.bloques.limpiar}} actúan sobre todo el bloque;
- para recuperar un aviso que quitaste, entra a {{panorama.historial.ver_todo}} y pulsa ↻ ({{tablas.accion.reactivar}}) en su fila.

**Elegir de quién recibes avisos.** Pulsa ⚙ {{panorama.avisos_de.boton}}, marca a las personas por tipo de aviso y pulsa {{comun.guardar}}.

**Publicar un aviso para tu equipo** (permiso «{{permisos.can_publish_panorama}}»):
1. Pulsa {{panorama.publicar.abrir}} en la cabecera.
2. Elige el tipo, escribe el título y el mensaje. Puedes pegar o elegir imágenes y tablas.
3. Elige qué niveles lo reciben (en una solicitud, para quién es), la fecha y, si quieres, un botón que lleve a otra pantalla.
4. Revisa la vista previa y pulsa {{panorama.publicar.publicar}}.

Para editar o retirar algo que publicaste, entra a {{panorama.publicar.publicadas}} y usa ✎ o ✕ en su fila.

**Observaciones.** Pulsa una observación para ver su detalle y, cuando esté atendida, {{panorama.observaciones.resolver}}.

## CAL

El {{comun.app.pestana.calendario}} muestra, mes a mes, lo que vence cada día: cobros (cuentas por cobrar) o pagos (cuentas por pagar).

**Cambiar de libro, de mes o de moneda.** En la cabecera del calendario están los botones «Cobros» y «Pagos», el mes y la moneda. La barra de controles tiene los mismos selectores de mes y moneda. Algunos niveles solo ven uno de los dos libros.

**Ver el detalle de un día.** Haz clic en el día. Cada día muestra sus primeras contrapartes y el total; el reloj de arena indica cuántas facturas de ese día ya están en la {{comun.app.pestana.agenda}}.

**Mandar facturas a la Agenda del día** (permiso «{{permisos.can_register_payments}}»): en el detalle del día, marca filas y pulsa {{tablas.accion.agregar_seleccion}}, o {{tablas.accion.agregar_todo}}, o el ＋ de una fila. Confirma. Una factura que ya está en la Agenda muestra ✓; pulsarlo la quita de la Agenda.

**Mover una fecha.** Marca filas, pulsa {{tablas.editar}} y luego {{tablas.accion.mover}}, y elige la nueva fecha. Si la fecha no cumple la política de pago del proveedor, HopDesk te avisa. {{tablas.accion.restaurar}} devuelve la fecha original.

**Etiquetar.** Marca filas, pulsa {{tablas.editar}} y elige «Etiqueta A» (urgente), «Etiqueta B» (urgente e importante), «Etiqueta C» (importante) o «Quitar etiqueta». En el calendario se ven como «● URG», «● URG+IMP» y «● IMP».

**Corregir una factura de SAP.** Pulsa ✎ en su fila, cambia lo que haga falta y pulsa {{comun.guardar}}. Si dejas un campo vacío, vuelve al valor de SAP.

**Eliminar.** Marca filas, pulsa {{tablas.editar}} y luego {{tablas.accion.eliminar}}. Lo eliminado va a la papelera. Una provisión ya pagada no se puede eliminar.

**Ver los datos de origen.** {{tablas.datos_sap.ver}} muestra las filas tal como llegaron de SAP.

**Convertir una provisión en pago.** En una fila de provisión, pulsa ⚡ (permiso «{{permisos.can_convert_provisiones}}»).

**El flujo de caja.** El botón «›» de la cabecera desliza el flujo de caja; «‹» o Esc regresa al calendario. Ahí eliges el rango de fechas, la agrupación (diaria, semanal o automática) y si las monedas van separadas o convertidas a una moneda base con su tipo de cambio. El saldo del día 0 se escribe en su celda. {{tablas.flujo.exportar}} exporta con esa misma configuración.

## VEN

{{comun.app.pestana.vencidos}} junta todo lo que vence hoy o ya venció y no se ha confirmado, de cobros y de pagos, para las empresas que elegiste. El número junto al nombre de la pestaña cuenta lo que venció en los últimos 7 días y sigue abierto.

**Revisar lo vencido.** Filtra por tipo (cobro o pago) o por etiqueta y abre los grupos. El filtro de intercompañía de la barra de controles también aplica.

**Mandar vencidos a la Agenda** (permiso «{{permisos.can_register_payments}}»): marca filas y pulsa {{tablas.accion.agregar_seleccion}} o {{tablas.accion.agregar_todo}}, y confirma.

**Etiquetar, mover, restaurar o eliminar.** Igual que en el detalle de un día del {{comun.app.pestana.calendario}}: {{tablas.editar}}, la acción y, si la pide, la confirmación.

**Ver la antigüedad por contraparte.** Cambia la vista de {{tablas.escalera.vista.facturas}} a {{tablas.escalera.vista.escalera}}. Cada contraparte aparece con su saldo por tramos de días vencidos y por vencer. Haz clic en una celda para ver esas facturas y actuar sobre ellas.

**Revisar todo contra SAP.** {{tablas.libro_sap.boton}} abre, en solo lectura, todas las filas de SAP de los libros que ves, sin filtro de fecha, y permite exportarlas a Excel.

## PH

La {{comun.app.pestana.agenda}} es la lista del día: los pagos y cobros que mandaste desde el {{comun.app.pestana.calendario}}, {{comun.app.pestana.vencidos}}, la búsqueda o {{comun.app.pestana.interco}}. Va por empresa (una pestaña por empresa) y por moneda. Desde aquí se genera el archivo de pagos para el banco y se confirma lo que se pagó o se cobró.

**Preparar el saldo del día.** {{tablas.agenda.cargar_saldos}} llena el {{tablas.agenda.saldo_apertura}} de cada empresa y moneda con el saldo de sus cuentas. También puedes escribirlo a mano (acepta negativos). Debajo ves lo que sale, lo que entra y la posición proyectada.

**Generar el archivo de pagos de una empresa.**
1. En la pestaña de la empresa, pulsa el botón «Archivo de pagos».
2. Revisa qué pagos entran y cuáles se quedan fuera (por ejemplo, un proveedor sin CLABE o fuera del catálogo), y la cuenta de origen.
3. Pulsa el botón de descarga.

{{tablas.pagos.boton_todos}} arma un solo ZIP con los archivos de todas las empresas (permiso «{{permisos.can_register_payments}}»).

**Corregir la cuenta de un proveedor.** En su fila, ⇕ cambia a otra cuenta del catálogo (solo por esta sesión). ✎ o 🔍 abre la ventana para vincular el proveedor con su registro del catálogo; eso sí se guarda.

**Confirmar pagos** (permiso «{{permisos.can_confirm_payments}}»):
1. En la empresa y moneda, marca los pagos. Si no marcas ninguno, se toman los que deja ver la búsqueda o el filtro.
2. Pulsa {{tablas.agenda.confirmar_pagos}}.
3. Elige la cuenta bancaria y la fecha de pago, y confirma.

Los pagos confirmados salen de la Agenda y quedan en el historial de {{comun.app.pestana.bancos}}. La empresa necesita una cuenta en esa moneda.

**Confirmar cobros.** Igual, con {{tablas.agenda.confirmar_cobros}}. Aquí la cuenta no es obligatoria.

**Quitar y vaciar.** {{tablas.agenda.quitar}} saca de la Agenda lo marcado; si venía de una provisión, la provisión vuelve a su lugar. {{tablas.agenda.vaciar}} quita todo lo pendiente, después de confirmarlo.

**Pagos entre empresas del grupo.** {{tablas.agenda.mapa_ic}} abre el mapa de {{comun.app.pestana.interco}} con la empresa ya elegida.

## BNC

{{comun.app.pestana.bancos}} muestra los saldos y los movimientos de cada cuenta bancaria. Aquí se importa el estado de cuenta y se revisan o deshacen las confirmaciones de pagos y cobros. Las cuentas se dan de alta en {{comun.app.boton.configuracion}} → {{tablas.ajustes.hub.cuentas}}. Para cambiar algo en Bancos hace falta el permiso «{{permisos.can_manage_bancos}}».

**Ver los movimientos.** En {{tablas.bancos.ui.tab.libro}} elige la cuenta y el periodo, si quieres ver egresos, ingresos o todos, y si incluir comisiones. Arriba están las tarjetas de saldo por cuenta.

**Importar un estado de cuenta.**
1. En {{tablas.bancos.ui.tab.importar}}, elige el archivo TXT del banco.
2. Revisa la empresa detectada y la cuenta a la que se importará.
3. Revisa la vista previa; lo que ya estaba importado no se repite.
4. Pulsa el botón de importar.

Al importar, HopDesk concilia solo los movimientos que coinciden exactamente con una confirmación: mismo sentido, misma moneda, mismo importe y misma fecha.

**Registrar un movimiento a mano.** En el libro, pulsa {{tablas.bancos.ui.agregar}}, llena la ventana y guarda. Solo los movimientos manuales se pueden editar (✎).

**Eliminar movimientos.** Márcalos en el libro y pulsa {{tablas.bancos.eliminar}}. Un movimiento manual eliminado se recupera desde la {{tablas.bancos.ui.papelera}} con ↶.

**Deshacer una confirmación.** En {{tablas.bancos.ui.tab.historial}} → {{tablas.bancos.ui.historial_confirmaciones}}, pulsa ↶ en la fila y confirma. La factura vuelve a quedar pendiente en el {{comun.app.pestana.calendario}}. Con ✕ la confirmación va a la papelera junto con su movimiento; si pagaba una provisión, la provisión vuelve a pendiente.

**Importaste a la cuenta equivocada.** En la {{tablas.bancos.ui.papelera}}, abre {{tablas.bancos.ui.reasignar_titulo}}, elige la importación y la cuenta correcta, y confirma. También puedes eliminar esa importación completa.

**Exportar el libro.** El botón de exportar del libro respeta los filtros y la búsqueda de la tabla.

## IC

{{comun.app.pestana.interco}} muestra lo que las empresas del grupo se deben entre sí, con los datos de SAP. Se consulta; lo único que se manda de aquí es a la {{comun.app.pestana.agenda}}.

**Revisar los saldos.** Arriba están los totales por cobrar y por pagar entre empresas. En la tabla de saldos, pulsa ℹ o haz doble clic en una fila para ver sus facturas y su antigüedad. Cierra el detalle con ✕.

**Mandar facturas a la Agenda** (permiso «{{permisos.can_register_payments}}»): en el detalle, pulsa ＋ en una factura, o márcalas y usa {{tablas.accion.agregar_seleccion}}. Las ya confirmadas no se mandan.

**Armar un plan de pago en el mapa.**
1. Cambia a {{tablas.interco.vista_mapa}}. Elige la empresa objetivo y la moneda.
2. Haz clic en una flecha para ver lo que una empresa le debe a otra, marca facturas y pulsa {{tablas.mapa.agregar_plan}}.
3. Pulsa {{tablas.mapa.enviar_agenda}}.

Si no aparecen facturas, revisa que los códigos de intercompañía estén en {{comun.app.boton.configuracion}} → {{tablas.ajustes.hub.intercompany}} y vuelve a cargar los datos.

## PSV

{{comun.app.pestana.pasivos}} lleva los pasivos que se repiten (regulares, financieros y tarjetas) y sus provisiones: los pagos que HopDesk espera en cada fecha. Las provisiones también aparecen en el {{comun.app.pestana.calendario}}.

Arriba están {{tablas.pasivos.btn.agregar}} y {{tablas.pasivos.btn.provision_manual}}, y cuatro pestañas: {{tablas.pasivos.tab.tabla}}, {{tablas.pasivos.tab.lista}}, {{tablas.pasivos.tab.deuda}} y {{tablas.pasivos.tab.papelera}}.

**Ver las provisiones por fecha.** En {{tablas.pasivos.tab.tabla}}, elige cómo agrupar las fechas ({{tablas.pasivos.gran.dia}}, {{tablas.pasivos.gran.semana}}, {{tablas.pasivos.gran.mes}} o {{tablas.pasivos.gran.anio}}). Para moverte en el tiempo usa {{tablas.pasivos.ventana.antes}} y {{tablas.pasivos.ventana.despues}}. Puedes filtrar por empresa, categoría, subcategoría, moneda y tipo de provisión. La línea de resumen dice cuánto vence en los próximos 7 días por moneda.

**Crear un pasivo** (permiso «{{permisos.can_manage_pasivos}}»):
1. Pulsa {{tablas.pasivos.btn.agregar}}.
2. Elige la categoría. Los pasos que siguen dependen de ella:
   - regular: detalles y recurrencia;
   - financiero: detalles, términos y cargos;
   - tarjeta: detalles y configuración.
3. En la revisión, comprueba los datos y la política de pago, y pulsa {{comun.guardar}}.

HopDesk genera las provisiones futuras del pasivo.

**Editar un pasivo.** Pulsa ✎ en su fila, en {{tablas.pasivos.tab.tabla}} o en {{tablas.pasivos.tab.lista}}. El asistente abre en la revisión.

**Agregar una provisión suelta** (permiso «{{permisos.can_edit_provisiones}}»). Pulsa {{tablas.pasivos.btn.provision_manual}} y llena empresa, moneda, proveedor, importe, concepto y fecha. Termina con {{tablas.pasivos.manual.guardar}}.

**Trabajar una provisión** (permiso «{{permisos.can_convert_provisiones}}»). Haz clic en su celda de la tabla. Si la celda suma varias provisiones, primero elige cuál. En la ventana puedes:
- guardar cambios a la provisión;
- guardarla como comprobante;
- guardarla y mandarla a la {{comun.app.pestana.agenda}} de hoy;
- eliminarla.

Una provisión ya convertida se puede deshacer, salvo que su pago ya esté confirmado en {{comun.app.pestana.bancos}}.

**Pausar, eliminar y recuperar.** En {{tablas.pasivos.tab.lista}}:
- {{tablas.accion.inactivar}} pausa el pasivo y borra sus provisiones futuras. Al reanudarlo con {{tablas.accion.reactivar}}, edítalo para que vuelva a generarlas.
- {{tablas.accion.eliminar}} lo manda a la {{tablas.pasivos.tab.papelera}} con sus provisiones.
- Para recuperarlo, pulsa ↶ en la {{tablas.pasivos.tab.papelera}}.

**El costo de la deuda.** {{tablas.pasivos.tab.deuda}} muestra, en solo lectura, los pasivos con costo financiero y el servicio de la deuda de los próximos 12 meses.

## REQ

{{requisiciones.pestana}} sirve para pedir compras o pagos con su evidencia. Las requisiciones se ordenan en carpetas, que pueden tener presupuesto. Una requisición termina ligada a una provisión de {{comun.app.pestana.pasivos}}, y de ahí sigue hasta el pago. Para ver esta pestaña hace falta el permiso «{{permisos.can_view_requisiciones}}».

**Moverte entre carpetas.** A la izquierda están {{requisiciones.carpeta.todas}}, {{requisiciones.carpeta.general}} y el árbol de carpetas. Si la carpeta tiene presupuesto, arriba ves lo presupuestado, lo comprometido y lo disponible. Los interruptores {{requisiciones.solo_mias}} y {{requisiciones.ocultar_pagadas}} reducen la lista. Las fichas de arriba filtran por etapa (por aprobar, aprobada, pagada, etc.).

**Crear una requisición** (permiso «{{permisos.can_create_requisiciones}}»):
1. Pulsa {{requisiciones.nueva}}.
2. Llena el título, la carpeta, la empresa, el proveedor (opcional), el monto estimado, la moneda, la prioridad y las notas.
3. Agrega la evidencia: pega una captura o celdas de Excel con Ctrl+V, o arrastra archivos (PNG, JPG, WEBP, PDF o XLSX).
4. Pulsa {{requisiciones.crear}}.

**Ver, editar y comentar.** Pulsa ℹ o haz doble clic en la fila. El detalle muestra la evidencia, los comentarios y el historial. Para comentar, escribe en la caja y pulsa el botón de comentar. «Editar» aparece si la requisición no está pagada, cancelada ni rechazada y tienes el permiso «{{permisos.can_edit_requisiciones}}».

**Aprobar, devolver o rechazar** (solo si tu empresa encendió las aprobaciones en {{comun.app.pestana.empresas}}). Con el permiso «{{permisos.can_approve_requisiciones}}», en el detalle de una requisición de otra persona aparecen «Aprobar», «Devolver» y «Rechazar». Para devolver o rechazar hay que escribir un comentario. Nadie aprueba su propia requisición. El autor de una requisición devuelta la corrige y la manda otra vez a aprobar.

**Crear la provisión** (permiso «{{permisos.can_edit_provisiones}}»). En una requisición abierta o aprobada, pulsa {{tablas.accion.crear_provision}}. Se abre la provisión manual de {{comun.app.pestana.pasivos}} ya llena; al guardarla queda ligada a la requisición.

**Ordenar y limpiar.** Marca filas y usa {{requisiciones.accion.mover}} o {{requisiciones.accion.papelera}}. Las etiquetas se ponen igual. {{requisiciones.ver_papelera}} muestra lo que mandaste a la papelera y permite restaurarlo.

**Carpetas** (permiso «{{permisos.can_edit_requisiciones}}»). {{requisiciones.carpeta.nueva}} crea una carpeta, con su nombre, la carpeta que la contiene, las empresas, el color y, si quieres, un presupuesto con su moneda. ✎ junto a una carpeta la edita.

**Dar evidencia a una provisión que no la tiene.** {{requisiciones.desde_provision}} lista las provisiones sin requisición; márcalas y conviértelas en requisiciones ligadas.

## FC

{{comun.app.pestana.forecasting}} muestra las series de mercado (tasas e índices) que usa {{comun.app.pestana.pasivos}} para proyectar los pasivos financieros. También dice con qué método se proyecta cada serie y guarda el registro de consultas a las fuentes.

**Ver una serie.** En {{tablas.pronosticos.pestana.series}}, elige la métrica y el periodo. Verás la gráfica, el último valor, el promedio, el rango y cuántas observaciones hay. La insignia dice si la serie está al día.

**Traer datos nuevos.** {{tablas.pronosticos.series.actualizar}} trae los datos del periodo elegido (permiso «{{permisos.can_refresh_forecasting}}»). En {{tablas.pronosticos.pestana.consultas}}, {{tablas.pronosticos.consultas.actualizar_todas}} trae los últimos 30 días de todas las métricas activas (permiso «{{permisos.can_refresh_forecasting_all}}»).

**Cambiar el método de proyección** (permiso «{{permisos.can_edit_forecasting_subscriptions}}»). En {{tablas.pronosticos.pestana.metodos}}, pulsa ✎ en la suscripción, elige el método nuevo y pulsa {{comun.guardar}}. {{tablas.pronosticos.metodos.global}} crea una suscripción para una métrica que todavía no tiene.

**Revisar una consulta.** En {{tablas.pronosticos.pestana.consultas}}, filtra por estado, métrica u origen y pulsa ℹ para ver el detalle.

## RPT

{{comun.app.pestana.reporte}} arma un resumen financiero que se puede ver y descargar: los saldos de las cuentas bancarias por empresa y moneda, y el flujo semanal de cobros y pagos.

**Ver el reporte.** Al abrir la pestaña se genera solo, con el mes en curso y todas tus empresas.

**Cambiar el periodo o las empresas.** Pulsa {{tablas.reporte.ui.configuracion}}, ajusta las fechas y las empresas, y pulsa {{tablas.reporte.ui.aplicar}}.

**Descargar.** Los botones «HTML» y «PDF» descargan el reporte con la última configuración aplicada. Si el PDF no se puede generar, HopDesk entrega el HTML y te lo dice.

**Leerlo mejor.** {{tablas.reporte.ui.alejar}}, {{tablas.reporte.ui.acercar}} y {{tablas.reporte.ui.pantalla_completa}} cambian cómo se ve. {{tablas.reporte.ui.volver}} te lleva a {{comun.app.pestana.bancos}}.

## TIERS

{{comun.app.pestana.usuarios}} (en el menú del grupo) administra las cuentas de tu empresa: altas, bajas, nivel y permisos de cada persona, invitaciones, la actividad y los permisos por defecto de cada nivel. Para verla hace falta el permiso «{{permisos.can_view_tiers}}». Para cambiar algo, el permiso «{{permisos.can_edit_accounts}}».

Tiene cuatro pestañas: {{niveles.pestana.usuarios}}, {{niveles.pestana.actividad}}, {{niveles.pestana.invitaciones}} y {{niveles.pestana.config}}.

**Crear una cuenta.**
1. En {{niveles.pestana.usuarios}}, pulsa {{niveles.cupo.boton.nueva}}. Si ya no hay lugares, el botón dice {{niveles.cupo.boton.solicitar}}.
2. Llena el nombre, el usuario (solo minúsculas, números y guion bajo), el puesto, el correo (opcional), la contraseña dos veces y el nivel.
3. Pulsa «Crear cuenta».

La contraseña lleva de 8 a 128 caracteres, con al menos un número y un símbolo. Solo puedes dar niveles iguales o menores al tuyo.

**Cambiar los datos o los permisos de una persona.**
1. Pulsa ✎ en su fila.
2. Cambia sus datos (o escribe una contraseña nueva; si la dejas vacía, no cambia).
3. Enciende o apaga cada permiso. La insignia dice si viene «Por nivel», si es «Personalizado» o si es «Obligatorio».
4. Pulsa «Guardar cambios».

**Eliminar una cuenta.** Pulsa ✕ en su fila y confirma. La cuenta deja de entrar y se oculta; su historial se conserva. No se puede eliminar la última cuenta de un nivel protegido.

**Invitar a alguien.** En {{niveles.pestana.invitaciones}}, escribe su correo y su nombre, elige el nivel inicial y pulsa {{niveles.invitaciones.enviar}}. La persona recibe un correo para activar su cuenta. ⊘ revoca una invitación pendiente.

**Ver quién hizo qué.** {{niveles.pestana.actividad}} es la bitácora de tu empresa. Con el permiso «{{permisos.can_view_payment_audit}}» puedes cambiar a la vista de archivos de pago.

**Cambiar los permisos por defecto de un nivel.**
1. En {{niveles.pestana.config}}, pulsa {{niveles.config.editar}}.
2. Confirma tu contraseña (o tu huella).
3. Marca o desmarca los permisos de cada nivel y guarda.

Lo que cambies aquí vale para todas las cuentas de ese nivel que no tengan ese permiso personalizado.

## EMP

{{comun.app.pestana.empresas}} (en el menú del grupo) lleva el catálogo de empresas del grupo y la configuración general. Para verla hace falta el permiso «{{permisos.can_manage_empresas}}».

**Dar de alta una empresa.** Pulsa {{tablas.empresas.ui.nueva}} y llena las iniciales (mayúsculas y números), la razón social, el nombre corto, el RFC y, si los hay, otros nombres con los que aparece en el ERP o en el banco (uno por línea). Pulsa «Crear empresa».

**Editar una empresa.** Pulsa ✎ en su fila, cambia lo necesario y pulsa «Guardar cambios». El nombre corto no se cambia.

**Desactivar una empresa.** Pulsa ⊘ y confirma. La empresa sale de la lista.

**Conexiones al ERP** (permiso «{{permisos.can_configure_erp}}»). Pulsa 🔌 en la fila de la empresa. Ahí agregas, editas, pruebas o eliminas conexiones. Las contraseñas nunca se muestran: déjalas vacías para no cambiarlas.

**Configuración del grupo** (permiso «{{permisos.can_manage_group_branding}}»). Abajo de la tabla está {{tablas.empresas.ui.grupo.titulo}}:
- el nombre y el logo del grupo;
- {{comun.monedas.base.titulo}};
- la convención de días de los pasivos financieros y los países donde opera el grupo;
- cada cuántos días recordar una requisición por provisionar;
- si las requisiciones requieren aprobación;
- el tema de la empresa y los temas que pueden elegir los usuarios.

Pulsa {{tablas.empresas.ui.grupo.guardar}} para que los cambios queden.
