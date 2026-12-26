# =============================================================================
# tests/test_asesor_herramientas.R -- the advisor's seven tools
# (R/asesor_herramientas.R, ASESOR_IA_paso0 §1-§3, ASESOR_IA_paso1 §2, §5.3)
#   1  the registry against every tier: a tool is offered only when its tab
#      is visible (menu_visible) and its ledger seen (nivel_ve_libro); a
#      per-user grant on a narrow tier offers only what that tier sees
#   2  the definitions: strict, additionalProperties false, every property
#      required, no numeric/string constraints, {} and [] when empty
#   3  input validation (done here, since strict tools take no constraints)
#   4  each tool's figures on synthetic data
#   5  the whitelist of fields and no real data in any output; mutant: a tool
#      that adds a name fails both checks
#   6  a source that fails is «no_disponible», never 0
#   7  asesor_correr_herramienta(): not offered, permission lost since,
#      invalid input, unknown code, a tool that throws
# Run from project root:  Rscript tests/test_asesor_herramientas.R
# =============================================================================
cat("=== test_asesor_herramientas ===\n\n")
source("tests/helpers/asesor_base.R")
J <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
TODAS <- ASESOR_HERRAMIENTAS$id

cat("== 1. Registro contra niveles ==\n")
for (t in niveles_todos()) {
  u <- usuario_de(t, extra = "can_use_asesor")
  of <- asesor_herramientas_ofrecidas(u)
  vis <- menu_visible(u, HD_PESTANAS_FINANCIERAS)
  esperadas <- TODAS[vapply(seq_along(TODAS), function(i) {
    l <- ASESOR_HERRAMIENTAS$libro[i]
    isTRUE(vis[ASESOR_HERRAMIENTAS$pestana[i]]) && (is.na(l) || nivel_ve_libro(t, l))
  }, logical(1))]
  # the usage guide comes after the data tools (tests/test_asesor_ayuda.R)
  esperadas <- c(esperadas, ASESOR_AYUDA_ID)
  ok(sprintf("1.%s ofrecidas = pestana visible y libro visto, mas la guia (%s)", t, paste(of, collapse = ",")), identical(of, esperadas))
}
uc <- usuario_de("compras", extra = "can_use_asesor")
ok("1.compras con permiso suelto: solo lo de su pestana (hoy) y la guia", identical(asesor_herramientas_ofrecidas(uc), c("hoy", ASESOR_AYUDA_ID)))
# Luis, 2026-12-25 PM: finance, admin and dev from the start (it replaced
# "only Treasury"); a user's own override can still turn it off.
ok("1.permiso por omision: hopdesk, dev, admin, finance y el principal; ni analysis ni compras",
   setequal(Filter(function(t) puede(usuario_de(t), "can_use_asesor"), niveles_todos()),
            c(nivel_tope(), "hopdesk", "dev", "admin", "finance")))
ok("1.finance con el permiso; el permiso propio del usuario (override) lo apaga",
   puede(list(permisos = permisos_resueltos("finance")), "can_use_asesor") &&
     !puede(list(permisos = permisos_resueltos("finance", '{"can_use_asesor": false}')), "can_use_asesor"))
ok("1.sin usuario o nivel desconocido: nada", !length(asesor_herramientas_ofrecidas(NULL)) &&
     !length(asesor_herramientas_ofrecidas(list(user = "x", tier = "no_existe", permisos = list()))))
ok("1.cada herramienta tiene pestana que existe y funcion",
   all(ASESOR_HERRAMIENTAS$pestana %in% HD_PESTANAS_FINANCIERAS) && setequal(names(ASESOR_FUNCIONES), TODAS))

cat("\n== 2. Definiciones ==\n")
defs <- asesor_definiciones(TODAS)
ok("2.1 todas strict, con nombre y descripcion",
   all(vapply(defs, function(d) isTRUE(d$strict) && nzchar(d$name) && nzchar(d$description), logical(1))))
ok("2.2 additionalProperties false y required = todas las propiedades", all(vapply(defs, function(d) {
  s <- d$input_schema
  identical(s$type, "object") && identical(s$additionalProperties, FALSE) && setequal(unclass(s$required), names(s$properties))
}, logical(1))))
js <- asesor_json(defs)
ok("2.3 sin restricciones que strict no acepta", !grepl('"(minimum|maximum|minLength|maxLength|pattern|format|minItems)"', js))
ok("2.4 sin propiedades: {} y []", grepl('"properties":{},"required":[]', asesor_json(asesor_definiciones("hoy")), fixed = TRUE))
ok("2.5 dias es enum de enteros", identical(unlist(J(asesor_json(asesor_definiciones("pasivos_proximos")))[[1]]$input_schema$properties$dias$enum),
                                          ASESOR_DIAS_PASIVOS))
ok("2.6 las descripciones no traen datos ni no-ASCII raro", !length(datos_reales_en(js)))

cat("\n== 3. Validacion de entradas ==\n")
V <- asesor_validar_entrada
ok("3.1 vacia donde no hay propiedades", is.null(V("hoy", stats::setNames(list(), character()))))
ok("3.2 campo de mas o de menos", identical(V("hoy", list(x = 1)), "campos") && identical(V("pasivos_proximos", list()), "campos"))
ok("3.3 dias fuera del enum", is.null(V("pasivos_proximos", list(dias = 30L))) && identical(V("pasivos_proximos", list(dias = 31L)), "dias") &&
     identical(V("pasivos_proximos", list(dias = "30")), "dias"))
ok("3.4 contraparte: codigo C/R o vacio; un nombre no",
   is.null(V("cartera_vencida", list(contraparte = "C0001"))) && is.null(V("cartera_vencida", list(contraparte = "R0002"))) &&
   is.null(V("cuentas_por_pagar", list(contraparte = ""))) && identical(V("cartera_vencida", list(contraparte = "Aceros")), "contraparte") &&
   identical(V("cartera_vencida", list(contraparte = "P001")), "contraparte"))
ok("3.5 no lista", identical(V("hoy", "x"), "entrada"))

cat("\n== 4. Cifras ==\n")
ctx <- ctx_de("finance"); tb <- asesor_tabla_nueva()
corre <- function(id, entrada = stats::setNames(list(), character()), u = usuario_de("finance"), ctx_ = ctx, tabla = tb)
  asesor_correr_herramienta(id, entrada, TODAS, u, ctx_, tabla)
tot <- function(lst, mo, campo = "total") { x <- Filter(function(e) identical(e$moneda, mo), lst); if (length(x)) x[[1]][[campo]] else NA }

ps <- J(corre("pagos_semana")$contenido)
ok("4.1 pagos_semana: de hoy al domingo", identical(ps$desde, "2026-12-23") && identical(ps$hasta, "2026-12-27"))
ok("4.2 pagos_semana: totales por moneda (MXN primero) sin sumar monedas",
   identical(ps$totales[[1]]$moneda, "MXN") && tot(ps$totales, "MXN") == 153000 && tot(ps$totales, "MXN", "n") == 2 && tot(ps$totales, "USD") == 8000)
ok("4.3 pagos_semana: el mayor es el codigo de Aceros con 150000",
   identical(ps$mayores[[1]]$contraparte, "C0001") && ps$mayores[[1]]$monto == 150000 && identical(ps$mayores[[1]]$empresa, "NRS") &&
   identical(asesor_valor(tb, "C0001"), CONTRAPARTES$nombre[1]))
ok("4.4 pagos_semana: atrasado 51000 MXN; agenda pendiente sin lo confirmado",
   tot(ps$atrasados, "MXN") == 51000 && tot(ps$en_agenda, "MXN") == 150000 && tot(ps$en_agenda, "USD") == 8000)

h <- J(corre("hoy")$contenido)$secciones
ok("4.5 hoy: agenda, vencidos y anticipados", tot(h$agenda_pagos, "MXN") == 150000 && tot(h$agenda_vencidos, "MXN") == 150000 &&
     tot(h$agenda_anticipados, "USD") == 8000)
ok("4.6 hoy: por cobrar y por pagar hoy, atrasados", tot(h$por_cobrar_hoy, "USD") == 12500 && tot(h$cobros_atrasados, "MXN") == 217000 &&
     tot(h$por_pagar_hoy, "MXN") == 3000 && tot(h$pagos_atrasados, "MXN") == 51000)
hc <- J(asesor_correr_herramienta("hoy", stats::setNames(list(), character()), TODAS, uc, ctx_de("compras"), tb)$contenido)$secciones
ok("4.7 hoy con un nivel que no ve CxC: sin secciones de cobro", is.null(hc$por_cobrar_hoy) && is.null(hc$cobros_atrasados) &&
     !is.null(hc$por_pagar_hoy))

sb <- J(corre("saldos_bancos")$contenido)
ok("4.8 saldos: por empresa y moneda, redondeado; totales por moneda",
   length(sb$cuentas) == 3L && sb$cuentas[[1]]$saldo == 1234567 && tot(sb$totales, "MXN") == 1332567 && tot(sb$totales, "USD") == 45000)

pp <- J(corre("pasivos_proximos", list(dias = 30L))$contenido)
ok("4.9 pasivos 30 dias: solo provisionales en plazo, override primero",
   length(pp$proximos) == 2L && identical(pp$primera_fecha, "2026-12-30") && identical(pp$proximos[[2]]$fecha, "2027-01-05") &&
   tot(pp$totales, "MXN") == 85000 && tot(pp$totales, "USD") == 3200)
ok("4.10 pasivos: codigo P con el nombre del pasivo, o «sin nombre»",
   identical(asesor_valor(tb, pp$proximos[[1]]$pasivo), NOMBRE_PASIVO) &&
   identical(asesor_valor(tb, pp$proximos[[2]]$pasivo), tr("comun.asesor.pasivo_sin_nombre")))
pp7 <- J(corre("pasivos_proximos", list(dias = 7L))$contenido)
ok("4.11 pasivos 7 dias: el del 12-30 entra (inclusivo), el de enero no", length(pp7$proximos) == 1L)

cv <- J(corre("cartera_vencida", list(contraparte = ""))$contenido)
e_mxn <- Filter(function(e) identical(e$moneda, "MXN"), cv$escalera)[[1]]
ok("4.12 cartera: escalera MXN (1-30, +90, vencido, por vencer, total)",
   e_mxn$vencido_1_30 == 210000 && e_mxn$vencido_mas_90 == 7000 && e_mxn$vencido == 217000 && e_mxn$por_vencer == 55000 &&
   e_mxn$total == 272000)
cod_uno <- asesor_codigo(tb, "C", CONTRAPARTES$nombre[5])
ok("4.13 cartera: el mayor vencido es Cliente Prueba Uno (por codigo)", identical(cv$mayores[[1]]$contraparte, cod_uno) &&
     cv$mayores[[1]]$vencido == 210000)
cf <- J(corre("cartera_vencida", list(contraparte = cod_uno))$contenido)
ok("4.14 cartera filtrada por codigo C: solo esa contraparte", identical(cf$filtro, cod_uno) && length(cf$mayores) == 1L &&
     identical(cf$mayores[[1]]$contraparte, cod_uno))
cod_rfc <- cv$mayores[[1]]$rfc
cr <- J(corre("cartera_vencida", list(contraparte = cod_rfc))$contenido)
ok("4.15 cartera filtrada por codigo R", grepl("^R[0-9]{4}$", cod_rfc) && length(cr$mayores) == 1L)
cx <- corre("cartera_vencida", list(contraparte = "C0999"))
ok("4.16 codigo que no existe: error para el modelo, no datos", !cx$ok && grepl("codigo_desconocido", cx$contenido))
cp <- J(corre("cuentas_por_pagar", list(contraparte = ""))$contenido)
ok("4.17 cuentas por pagar: libro AP, montos en positivo", identical(cp$libro, "AP") &&
     all(vapply(cp$mayores, function(m) m$total >= 0, logical(1))))

fs <- J(corre("flujo_semanas")$contenido)
s1 <- fs$semanas[[1]]; s3 <- fs$semanas[[3]]
ok("4.18 flujo: 6 semanas, la primera de hoy al domingo", length(fs$semanas) == 6L && identical(s1$desde, "2026-12-23") &&
     identical(s1$hasta, "2026-12-27") && identical(s3$desde, "2027-01-04"))
ok("4.19 flujo: cobros, pagos y neto por moneda",
   tot(s1$totales, "MXN", "pagos") == 153000 && tot(s1$totales, "MXN", "neto") == -153000 &&
   tot(s1$totales, "USD", "cobros") == 12500 && tot(s1$totales, "USD", "neto") == 4500 &&
   tot(s3$totales, "MXN", "cobros") == 55000 && tot(s3$totales, "MXN", "pagos") == 20000)
ok("4.20 flujo: atrasados", tot(fs$atrasados, "MXN", "cobros") == 217000 && tot(fs$atrasados, "MXN", "pagos") == 51000)
vacio <- ctx_de("finance"); vacio$filas <- function(libro) DF_AP[0, ]
fv <- corre("flujo_semanas", ctx_ = vacio)
ok("4.21 flujo sin filas: semanas vacias, no truena", fv$ok && length(J(fv$contenido)$semanas) == 6L)

cat("\n== 5. Campos permitidos y cero datos reales ==\n")
salidas <- list(ps, h, sb, pp, cv, cf, cp, fs)
campos <- unique(unlist(lapply(salidas, asesor_campos)))
ok("5.1 solo campos de la lista blanca", all(campos %in% ASESOR_CAMPOS_PERMITIDOS), paste(setdiff(campos, ASESOR_CAMPOS_PERMITIDOS), collapse = ","))
crudos <- vapply(c("pagos_semana", "hoy", "saldos_bancos", "flujo_semanas"), function(i) corre(i)$contenido, "")
crudos <- c(crudos, corre("pasivos_proximos", list(dias = 90L))$contenido, corre("cartera_vencida", list(contraparte = ""))$contenido,
            corre("cuentas_por_pagar", list(contraparte = ""))$contenido)
ok("5.2 ninguna salida trae nombres, RFC, CLABE, correos ni UUID", !length(datos_reales_en(crudos)),
   paste(datos_reales_en(crudos), collapse = ", "))
orig <- ASESOR_FUNCIONES$pagos_semana
ASESOR_FUNCIONES$pagos_semana <- function(ctx, tabla, entrada) { r <- orig(ctx, tabla, entrada); r$nombre <- DF_AP$Parte[1]; r }
mut <- corre("pagos_semana")
ok("5.3 mutante (agrega el nombre): falla la lista blanca y el guardian",
   !all(asesor_campos(J(mut$contenido)) %in% ASESOR_CAMPOS_PERMITIDOS) && length(datos_reales_en(mut$contenido)) > 0L)
ASESOR_FUNCIONES$pagos_semana <- orig

cat("\n== 6. Fuente caida = no disponible ==\n")
nd <- function(x) identical(J(x$contenido)$estado, "no_disponible")
ok("6.1 filas AP caidas: pagos_semana no disponible", nd(corre("pagos_semana", ctx_ = ctx_de(falla = "filas_AP"))))
ok("6.2 bancos caidos: no disponible (nunca 0)", nd(corre("saldos_bancos", ctx_ = ctx_de(falla = "saldos"))))
ok("6.3 provisiones caidas: no disponible", nd(corre("pasivos_proximos", list(dias = 30L), ctx_ = ctx_de(falla = "provisiones"))))
ok("6.4 agenda caida: pagos_semana sigue, con en_agenda no disponible",
   identical(J(corre("pagos_semana", ctx_ = ctx_de(falla = "agenda"))$contenido)$en_agenda$estado, "no_disponible"))
ok("6.5 flujo con un libro caido: no disponible", nd(corre("flujo_semanas", ctx_ = ctx_de(falla = "filas_AR"))))
ok("6.6 hoy con CxC caida: esas secciones no disponibles",
   identical(J(corre("hoy", ctx_ = ctx_de(falla = "filas_AR"))$contenido)$secciones$por_cobrar_hoy$estado, "no_disponible"))

cat("\n== 7. Correr una herramienta ==\n")
r <- asesor_correr_herramienta("saldos_bancos", stats::setNames(list(), character()), c("hoy"), usuario_de("finance"), ctx, tb)
ok("7.1 no ofrecida en la conversacion: error", !r$ok && grepl("herramienta_no_disponible", r$contenido))
r <- asesor_correr_herramienta("pagos_semana", stats::setNames(list(), character()), TODAS, uc, ctx, tb)
ok("7.2 ofrecida, pero el usuario ya no ve su pestana: error", !r$ok && grepl("herramienta_no_disponible", r$contenido))
r <- asesor_correr_herramienta("borrar_todo", list(), c(TODAS, "borrar_todo"), usuario_de("finance"), ctx, tb)
ok("7.3 nombre inventado: error", !r$ok)
r <- corre("pasivos_proximos", list(dias = 365L))
ok("7.4 entrada invalida: error con el motivo", !r$ok && grepl("entrada_invalida:dias", r$contenido))
ASESOR_FUNCIONES$saldos_bancos <- function(ctx, tabla, entrada) stop("boom con datos internos")
r <- q(corre("saldos_bancos"))
ok("7.5 una herramienta que truena: no disponible, sin el mensaje interno",
   r$ok && nd(r) && !grepl("boom", r$contenido))

terminar_prueba("test_asesor_herramientas")
