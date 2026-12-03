# COTIZADOR GLOBAL LaPals | CAS 2026 | 24/10/2026
# UN SOLO ARCHIVO: contiene datos, modelo, cálculos e interfaz Shiny.
# USO: abrir este archivo en RStudio y pulsar Source.
# También: Rscript Cotizador_LaPals.R
# Requisito: R y paquete shiny. Si falta, instalar UNA VEZ desde R:
# install.packages("shiny")
# Luego funciona sin Internet, sin Excel, sin CSV y sin otros scripts.
# Puede mover o compartir SOLO este archivo; no depende de su carpeta.
# Para detener la aplicación: Stop en RStudio o Ctrl+C.
# El ejemplo contractual aplica un ajuste agregado supuesto a la prima pura.
# No se estima una tarifa por perfil ni el efecto de un deducible por siniestro.
# Fuente numérica: Excel del equipo con fecha media objetivo 31/12/2027.
# Fundamento: Werner y Modlin, quinta edición, cap. 8 pp. 141–142;
# cap. 6 p. 113 y pp. 115–116. Cotizador: despeje de prima pura.

if (.Platform$OS.type == "windows" && !isTRUE(l10n_info()[["UTF-8"]])) {
  suppressWarnings(try(Sys.setlocale("LC_CTYPE", "English_United States.utf8"), silent = TRUE))
}

# Puerto local: puede cambiarlo si ya está ocupado.
puerto <- getOption("lapals.puerto", 3844L)

# 1. PAQUETE Y BIBLIOTECA LOCAL
# LaPals · Simulador global. Modelo copiado sin cambios de la versión 19/10.
if (.Platform$OS.type == "windows") {
  version_r <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
  raices <- unique(c(Sys.getenv("LOCALAPPDATA"), file.path(Sys.getenv("USERPROFILE"), "AppData", "Local")))
  bibliotecas <- file.path(raices, "R", "win-library", version_r)
  .libPaths(c(bibliotecas[dir.exists(bibliotecas)], .libPaths()))
}
if (!requireNamespace("shiny", quietly = TRUE))
  stop("Falta shiny. Instale una sola vez: install.packages('shiny')", call. = FALSE)
library(shiny)

# 2. DATOS Y MOTOR ACTUARIAL
# Modelo del Excel del equipo. Las funciones de cálculo no leen ni escriben archivos.
# Tasas expresadas como proporciones; importes por unidad de exposición.

constants_BASE <- list(
  t_hist = 0.02823566185271842,
  t_pros = 0.02823566185271842,
  fecha_origen = as.Date("2024-11-15"),
  fecha_objetivo = as.Date("2027-12-31"),
  ulae = 0.04,
  gasto_fijo = 49.8386465293806,
  gasto_variable = 0.133541297558273,
  utilidad = 0.05,
  multiplicador_desarrollo = 1,
  multiplicador_exposiciones = 1
)

# Datos integrados: extracción de las tres cohortes del Excel del equipo.
# No se leen archivos CSV ni Excel al ejecutar este script.
cohortes_BASE <- data.frame(
  cohorte = c("2024-T2", "2024-T3", "2024-T4"),
  exposiciones = c(190.95, 221.10000000000002, 201),
  pagado = c(160982.76952731342, 87800.92907152927, 33101.808514622746),
  fda = c(4.168509432356985, 6.728589820668169, 25.54432251033343),
  anios_historicos = c(0.5, 0.25, 0),
  stringsAsFactors = FALSE
)

validar_cohortes <- function(datos) {
  columnas <- c("cohorte", "exposiciones", "pagado", "fda", "anios_historicos")
  if (!is.data.frame(datos) || !all(columnas %in% names(datos)) || nrow(datos) < 1L)
    stop("Se requieren las columnas cohorte, exposiciones, pagado, fda y anios_historicos.", call. = FALSE)
  numericas <- columnas[-1]
  if (anyNA(datos[, columnas, drop = FALSE]) ||
      any(!vapply(datos[, numericas, drop = FALSE], is.numeric, logical(1))) ||
      any(!is.finite(as.matrix(datos[, numericas, drop = FALSE]))))
    stop("Las cohortes deben contener datos completos y valores numéricos finitos.", call. = FALSE)
  if (any(datos$exposiciones <= 0) || any(datos$pagado < 0) ||
      any(datos$fda < 1) || any(datos$anios_historicos < 0))
    stop("Revisar exposiciones, pagos, FDA o periodos históricos.", call. = FALSE)
  if (anyDuplicated(datos$cohorte))
    stop("Cada cohorte debe aparecer una sola vez.", call. = FALSE)
  invisible(TRUE)
}

# Función pura: aplica desarrollo, historia, futuro y ULAE a cada cohorte.
# ajustes admite cualquier nombre de constants_BASE y conserva los demás.
calcular_modelo <- function(ajustes = list(), datos = cohortes_BASE) {
  validar_cohortes(datos)
  if (!is.list(ajustes) || (length(ajustes) > 0L && is.null(names(ajustes))))
    stop("ajustes debe ser una lista con nombres.", call. = FALSE)
  desconocidos <- setdiff(names(ajustes), names(constants_BASE))
  if (length(desconocidos))
    stop(paste("Ajustes no reconocidos:", paste(desconocidos, collapse = ", ")), call. = FALSE)
  p <- constants_BASE
  for (nombre in names(ajustes)) p[nombre] <- ajustes[nombre]
  for (nombre in c("fecha_origen", "fecha_objetivo")) {
    p[[nombre]] <- as.Date(p[[nombre]])
    if (length(p[[nombre]]) != 1L || is.na(p[[nombre]]))
      stop("Las fechas deben ser válidas y únicas.", call. = FALSE)
  }
  nums <- setdiff(names(constants_BASE), c("fecha_origen", "fecha_objetivo"))
  for (nombre in nums) {
    x <- p[[nombre]]
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x))
      stop(paste("Valor numérico inválido:", nombre), call. = FALSE)
  }
  dias <- as.numeric(p$fecha_objetivo - p$fecha_origen)
  if (dias < 0 || p$t_hist <= -1 || p$t_pros <= -1 ||
      any(c(p$ulae, p$gasto_fijo, p$gasto_variable, p$utilidad) < 0) ||
      p$multiplicador_desarrollo <= 0 || p$multiplicador_exposiciones <= 0)
    stop("Los supuestos están fuera del dominio del modelo.", call. = FALSE)
  rsp <- 1 - p$gasto_variable - p$utilidad
  if (rsp <= 0) stop("Gastos variables más utilidad deben ser menores a 100%.", call. = FALSE)
  horizonte <- dias / 365
  factor_futuro <- (1 + p$t_pros)^horizonte
  d <- datos
  d$exposiciones_base <- d$exposiciones
  d$exposiciones <- d$exposiciones * p$multiplicador_exposiciones
  d$ultimate <- d$pagado * d$fda * p$multiplicador_desarrollo
  d$factor_historico <- (1 + p$t_hist)^d$anios_historicos
  d$ultimate_homologado <- d$ultimate * d$factor_historico
  d$factor_prospectivo <- factor_futuro
  d$siniestros_sin_ulae <- d$ultimate_homologado * factor_futuro
  d$ulae <- d$siniestros_sin_ulae * p$ulae
  d$siniestros <- d$siniestros_sin_ulae * (1 + p$ulae)
  d$prima_pura <- d$siniestros / d$exposiciones
  exposiciones <- sum(d$exposiciones)
  siniestros <- sum(d$siniestros)
  pp <- siniestros / exposiciones
  pc <- (pp + p$gasto_fijo) / rsp
  composicion <- c("Siniestros con ULAE" = pp,
                  "Gasto fijo" = p$gasto_fijo,
                  "Gasto variable" = pc * p$gasto_variable,
                  "Utilidad objetivo" = pc * p$utilidad)
  list(prima_comercial = pc, prima_pura = pp, rsp = rsp,
       siniestros = siniestros, siniestros_sin_ulae = sum(d$siniestros_sin_ulae),
       ulae = sum(d$ulae), exposiciones = exposiciones, detalle = d,
       costo_ultimo_homologado = sum(d$ultimate_homologado),
       factor_prospectivo = factor_futuro, horizonte = horizonte, dias = dias,
       fecha_origen = p$fecha_origen, fecha_objetivo = p$fecha_objetivo,
       parametros = p, composicion = composicion)
}

# Los cuatro escenarios predeterminados se aplican con precisión completa.
ajustes_predeterminados <- function() {
  list(base = list(),
       inflacion = list(t_pros = 2 * constants_BASE$t_pros),
       utilidad = list(utilidad = 0.10),
       ambas = list(t_pros = 2 * constants_BASE$t_pros, utilidad = 0.10))
}

escenarios_predeterminados <- function(datos = cohortes_BASE) {
  ajustes <- ajustes_predeterminados()
  escenarios <- lapply(ajustes, calcular_modelo, datos = datos)
  p_base <- escenarios$base$prima_comercial
  for (nombre in names(escenarios)) {
    escenarios[[nombre]]$escenario <- nombre
    escenarios[[nombre]]$variacion_base <- escenarios[[nombre]]$prima_comercial / p_base - 1
    escenarios[[nombre]]$diferencia_base <- escenarios[[nombre]]$prima_comercial - p_base
  }
  escenarios
}

# 3. COTIZADOR
# Extensiones algebraicas del modelo global; no modifican cohortes ni gastos.
validar_escalar <- function(x, nombre, minimo = -Inf, maximo = Inf) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < minimo || x > maximo)
    stop(paste0(nombre, ": ingrese un número finito entre ", minimo, " y ", maximo, "."), call. = FALSE)
  invisible(TRUE)
}

cotizar_inverso <- function(prima_objetivo, costo, fijo, variable, utilidad) {
  validar_escalar(prima_objetivo, "Prima objetivo", .Machine$double.xmin)
  validar_escalar(costo, "Costo con ULAE", 0)
  validar_escalar(fijo, "Gasto fijo", 0)
  validar_escalar(variable, "Gasto variable", 0, 1)
  validar_escalar(utilidad, "Utilidad objetivo", 0, 1)
  disponible <- 1 - variable - utilidad
  if (disponible <= 0)
    stop("Gasto variable más utilidad deben ser menores a 100%.", call. = FALSE)
  admisible <- prima_objetivo * disponible - fijo
  # Tolerancia solo para identificar la frontera cero ante ruido numérico.
  if (abs(admisible) < 1e-10) admisible <- 0
  reduccion <- max(0, costo - admisible)
  viable <- admisible >= 0
  list(prima_objetivo = prima_objetivo,
       margen = 1 - variable - (costo + fijo) / prima_objetivo,
       costo_admisible = admisible, reduccion = reduccion,
       proporcion = if (costo > 0 && viable) reduccion / costo else NA_real_,
       viable = viable, prima_minima_sin_costo = fijo / disponible,
       prima_indicada = (costo + fijo) / disponible,
       holgura = max(0, admisible - costo))
}


# Proyección propia del gasto fijo. No usa la tendencia de siniestros.
proyectar_gasto_fijo <- function(fijo, tasa, anios = 1) {
  validar_escalar(fijo, "Gasto fijo inicial", 0)
  validar_escalar(tasa, "Tasa de gasto fijo", -1 + .Machine$double.eps)
  validar_escalar(anios, "Años de gasto fijo", 0)
  factor <- (1 + tasa)^anios
  proyectado <- fijo * factor
  if (!is.finite(factor) || !is.finite(proyectado))
    stop("La proyección del gasto fijo excede el rango numérico; revise tasa y años.", call. = FALSE)
  list(base = fijo, tasa = tasa, anios = anios, factor = factor, proyectado = proyectado)
}

# Supuesto agregado sobre prima pura con ULAE, por exposición.
# El ajuste fijo NO representa el valor de un deducible por siniestro.
ejemplo_prima_pura <- function(prima_pura, ajuste_fijo, participacion, fijo, variable, utilidad) {
  validar_escalar(prima_pura, "Prima pura con ULAE", 0)
  validar_escalar(ajuste_fijo, "Ajuste supuesto por exposición", 0)
  validar_escalar(participacion, "Participación del asegurado", 0, 1)
  validar_escalar(fijo, "Gasto fijo", 0)
  validar_escalar(variable, "Gasto variable", 0, 1)
  validar_escalar(utilidad, "Utilidad objetivo", 0, 1)
  disponible <- 1 - variable - utilidad
  if (disponible <= 0)
    stop("Gasto variable más utilidad deben ser menores a 100%.", call. = FALSE)
  tras_ajuste <- max(0, prima_pura - ajuste_fijo)
  nueva <- tras_ajuste * (1 - participacion)
  prima_inicial <- (prima_pura + fijo) / disponible
  prima_nueva <- (nueva + fijo) / disponible
  list(prima_pura = prima_pura, ajuste_efectivo = prima_pura - tras_ajuste,
       tras_ajuste = tras_ajuste, coaseguro_monto = tras_ajuste * participacion,
       nueva = nueva, reduccion = prima_pura - nueva,
       prima_inicial = prima_inicial, prima_nueva = prima_nueva,
       fijo = fijo, variable = variable, utilidad = utilidad)
}

# 4. INTERFAZ Y SERVIDOR
css_lapals <- "
      body{background:#f4f7f8;color:#17364b;font-family:'Segoe UI',Arial,sans-serif;font-size:16px}
      .navbar-default{background:#17364b;border:0;border-radius:0;min-height:68px;margin-bottom:22px}
      .navbar-default .navbar-brand{color:white;height:68px;padding:11px 24px;font-size:25px;font-weight:700}
      .brand span{display:block;font-size:11px;font-weight:400;letter-spacing:1px;margin-top:5px}
      .navbar-default .navbar-nav>li>a{color:#d8e6eb;padding-top:24px;padding-bottom:24px}
      .navbar-default .navbar-nav>.active>a,.navbar-default .navbar-nav>.active>a:hover{background:#176b73;color:white}
      .navbar-default .navbar-nav>li>a:hover{background:#24495f;color:white}
      .container-fluid{max-width:1440px;margin:auto;padding-left:24px;padding-right:24px}
      h2{font-size:28px;font-weight:700;margin:0 0 8px} h3{font-size:19px;font-weight:700;margin:0 0 14px}
      .intro{margin-bottom:18px}.note,.label-text{font-size:13px;color:#60727e;line-height:1.5}
      .metric-grid{display:grid;grid-template-columns:repeat(3,1fr);gap:12px;margin-bottom:16px}
      .metric,.panel-card{background:white;border:1px solid #dae5e9;border-radius:10px;padding:18px;margin-bottom:15px}
      .metric-grid .metric{margin-bottom:0}.value{font-size:30px;font-weight:700;margin-top:5px;line-height:1.3}
      .reading{background:#e5f0f1;border-left:4px solid #176b73;padding:14px 18px;margin-bottom:15px;line-height:1.5}
      .reading p{margin:0}.warning{background:#fff1e5;border-color:#b76c47}.pill{font-size:13px;font-weight:600;color:#176b73}
      .btn-primary{background:#176b73;border-color:#176b73}.btn-primary:hover,.btn-primary:focus{background:#10545b;border-color:#10545b}
      .btn{border-radius:7px;white-space:normal}.actions{display:grid;grid-template-columns:repeat(4,1fr);gap:9px;margin:12px 0 16px}
      .actions .btn{padding:12px 8px;font-weight:600}.control-label{font-size:14px}.form-control{border-color:#cbdbe2}
      .table{font-size:14px}.table>thead>tr>th{border-bottom:2px solid #cbdbe2}summary{font-weight:600;cursor:pointer;margin:12px 0}
      .shiny-output-error-validation{color:#9b5636;font-size:15px}.source{font-size:12px;color:#60727e;margin-top:14px}
      .hint{font-size:12px;line-height:1.45;color:#74828b;margin:10px 0 0}
      .scope-footer{display:flex;justify-content:flex-end;align-items:center;gap:14px;margin:4px 0 20px}
      .scope-footer .action-button{font-size:12px;color:#176b73;text-decoration:none}
      .definition{padding:11px 0;border-bottom:1px solid #edf1f3}.definition:last-child{border-bottom:0;padding-bottom:0}
      .definition:first-of-type{padding-top:0}.definition strong{font-size:14px}.definition p{font-size:14px;color:#60727e;line-height:1.55;margin:5px 0 0}
      .scope-item{margin:0 0 22px}.scope-item h4{font-size:15px;font-weight:600;margin:0 0 7px}
      .scope-item p{font-size:14px;line-height:1.6;color:#60727e;margin:0}
      .technical-details{border-top:1px solid #e6edf0;padding-top:6px;margin-top:12px}
      .technical-details summary{font-size:14px}.technical-details pre{white-space:pre-wrap;background:#f5f8f9;border:0;padding:16px;line-height:1.7}
      .context-bar{background:#edf4f5;border:1px solid #dce8eb;border-radius:9px;padding:12px 17px;margin-bottom:16px;font-size:14px;line-height:1.6}
      .reading{font-size:14px}.table-responsive{border:0}.form-actions{display:flex;flex-wrap:wrap;gap:8px;margin-top:12px}
      .form-actions .btn-primary{padding:9px 18px}.subtle-tag{font-size:12px;color:#60727e;margin:12px 0 0}
      @media(max-width:850px){.metric-grid{grid-template-columns:1fr}.actions{grid-template-columns:repeat(2,1fr)}.container-fluid{padding-left:14px;padding-right:14px}.value{font-size:27px}}
    
      .formula{white-space:pre-wrap;background:#f5f8f9;border:0;padding:16px;line-height:1.7;font-size:13px}
      .expense-reading{background:#edf4f5;padding:12px;border-radius:7px;margin-bottom:10px;font-size:14px}.expense-reading p{margin:0 0 5px}.expense-reading p:last-child{margin-bottom:0}
"
datos <- cohortes_BASE
escenarios <- escenarios_predeterminados(datos)
referencia <- escenarios$base
nombres <- c(base = "Base · utilidad 5%", inflacion = "Tendencia doble · utilidad 5%",
             utilidad = "Tendencia base · utilidad 10%", ambas = "Ambas condiciones · utilidad 10%")
money <- function(x) paste0("$", formatC(x, format = "f", digits = 2, big.mark = ","))
pct <- function(x, digits = 2) paste0(formatC(100 * x, format = "f", digits = digits), "%")
numero <- function(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")
tarjeta <- function(etiqueta, salida) div(class = "metric", div(class = "label-text", etiqueta),
  div(class = "value", textOutput(salida, inline = TRUE)))
lectura_error <- function(e) validate(need(FALSE, conditionMessage(e)))

ui <- navbarPage(
  title = div(class = "brand", "LaPals", span("CAS 2026 · PrismAuto RC")),
  id = "menu", selected = "Escenarios", collapsible = TRUE,
  header = tags$head(tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$style(HTML(css_lapals))),
  tabPanel("Escenarios",
    div(class = "intro", h2("De los supuestos a la prima global"),
      p(class = "note", "PrismAuto RC · Importes por exposición · Fecha media objetivo: 31/12/2027.")),
    div(class = "actions", actionButton("base", "Base · 5%"), actionButton("inflacion", "Tendencia doble · 5%"),
      actionButton("utilidad", "Utilidad 10%"), actionButton("ambas", "Ambas · 10%")),
    fluidRow(
      column(4, div(class = "panel-card", h3("Escenario seleccionado"),
        uiOutput("nombre_activo"),
        numericInput("tendencia", "Tendencia prospectiva anual (%)", 100 * constants_BASE$t_pros, min = -15, max = 10, step = .01),
        numericInput("utilidad_pct", "Margen objetivo sobre prima (%)", 5, min = 0, max = 20, step = .1),
        uiOutput("aviso_controles"),
        tags$hr(), h4("Proyección del gasto fijo"),
        numericInput("inflacion_gastos", "Tasa anual i del gasto fijo (%)", 0, min = -99.99, step = .1),
        numericInput("anios_gastos", "Años de proyección del gasto fijo", 1, min = 0, step = .25),
        uiOutput("detalle_gasto"),
        p(class = "hint", "F proyectado = F × (1 + i)^n. Plazo independiente de la proyección de siniestros."),
        actionButton("pasar", "Usar esta prima en el cotizador →", class = "btn-primary"),
        p(class = "subtle-tag", "Segunda fase: utilidad objetivo de 10%."))),
      column(8,
        div(class = "metric-grid", tarjeta("Prima global indicada / exposición", "prima"),
          tarjeta("Cambio vs. base inicial", "variacion"), tarjeta("Prima pura con ULAE / exposición", "costo")),
        div(class = "panel-card", h3("Prima indicada según tendencia y utilidad"),
          plotOutput("mapa", height = "330px", click = "mapa_click"),
          p(class = "hint", "Selecciona un punto del mapa para explorar. El mapa incorpora el gasto fijo proyectado.")))),
    div(class = "panel-card", h3("Comparación de escenarios"),
      div(class = "table-responsive", tableOutput("tabla_escenarios")),
      p(class = "hint", "Referencia inicial: $4,868.68. Las cuatro filas usan la proyección del gasto fijo seleccionada."))),
  tabPanel("Cotizador",
    div(class = "intro", h2("¿Qué exige una prima objetivo?"),
      p(class = "note", "Evalúa el margen y la meta de costo con el escenario seleccionado.")),
    div(class = "context-bar", uiOutput("contexto_inverso")),
    fluidRow(
      column(4, div(class = "panel-card", h3("Define tu prima objetivo"),
        numericInput("prima_objetivo", "Prima objetivo por exposición ($)", escenarios$base$prima_comercial, min = .01, step = .01),
        div(class = "form-actions", actionButton("evaluar_prima", "Evaluar prima", class = "btn-primary"),
          actionButton("copiar_prima", "Usar prima indicada")),
        p(class = "hint", "Ingresa el importe que quieras evaluar."))),
      column(8,
        div(class = "metric-grid", tarjeta("Margen esperado con costos actuales", "margen"),
          tarjeta("Meta de reducción / exposición", "reduccion"), tarjeta("Meta / costo esperado con ULAE", "reduccion_pct")),
        uiOutput("conclusion_inversa"),
        div(class = "panel-card", h3("Distribución de la prima objetivo"),
          div(class = "table-responsive", tableOutput("presupuesto"))))),
    p(class = "hint", "La reducción es una meta pendiente de acreditar neta de implementación.")),
  tabPanel("Ejemplo contractual",
    div(class = "intro", h2("¿Cómo cambia la prima al ajustar la prima pura?"),
      p(class = "note", "Supuesto ilustrativo sobre la prima pura con ULAE por exposición.")),
    div(class = "context-bar", uiOutput("contexto_contractual")),
    fluidRow(
      column(4, div(class = "panel-card", h3("Deducible y coaseguro"),
        numericInput("deducible_pp", "Reducción supuesta por deducible ($ / exposición)", 1000, min = 0, step = 50),
        numericInput("coaseguro_pct", "Coaseguro: participación del asegurado (%)", 10, min = 0, max = 100, step = 1),
        p(class = "hint", "Primero se resta el ajuste supuesto; el coaseguro se aplica al remanente."),
        p(class = "note", "Es un ajuste agregado supuesto, no una estimación de un deducible por siniestro con los datos del caso."))),
      column(8,
        div(class = "metric-grid", tarjeta("Prima pura con ULAE ajustada", "pp_contractual"),
          tarjeta("Reducción supuesta / exposición", "reduccion_contractual"),
          tarjeta("Prima comercial ilustrativa", "prima_contractual")),
        div(class = "panel-card", h3("Del ajuste a la prima"),
          div(class = "table-responsive", tableOutput("tabla_contractual")),
          tags$pre(class = "formula", "PP nueva = máx(PP − D, 0) × (1 − c)\nPrima = (PP nueva + F proyectado) / (1 − V − q)")),
        p(class = "hint", "D: ajuste supuesto por deducible sobre la prima pura, por exposición. c: participación del asegurado. F y V conservan las bases del escenario; ULAE ya está incluido."))))
)

server <- function(input, output, session) {
  estado <- reactiveValues(tendencia = constants_BASE$t_pros, utilidad = .05, nombre = "base")
  gasto_actual <- reactive(tryCatch(
    proyectar_gasto_fijo(constants_BASE$gasto_fijo, input$inflacion_gastos / 100, input$anios_gastos), error = lectura_error))
  actual <- reactive(calcular_modelo(list(t_pros = estado$tendencia, utilidad = estado$utilidad,
    gasto_fijo = gasto_actual()$proyectado), datos))
  escenarios_actuales <- reactive({
    ajustes <- ajustes_predeterminados()
    lapply(ajustes, function(a) { a$gasto_fijo <- gasto_actual()$proyectado; calcular_modelo(a, datos) })
  })
  seleccionar <- function(tendencia, utilidad, nombre) {
    estado$tendencia <- tendencia; estado$utilidad <- utilidad; estado$nombre <- nombre
    freezeReactiveValue(input, "tendencia"); freezeReactiveValue(input, "utilidad_pct")
    updateNumericInput(session, "tendencia", value = 100 * tendencia)
    updateNumericInput(session, "utilidad_pct", value = 100 * utilidad)
  }
  for (clave in names(nombres)) local({
    k <- clave
    observeEvent(input[[k]], {
      p <- escenarios[[k]]$parametros
      seleccionar(p$t_pros, p$utilidad, k)
    }, ignoreInit = TRUE)
  })
  observeEvent(input$tendencia, {
    x <- input$tendencia
    if (is.numeric(x) && length(x) == 1 && is.finite(x) && x >= -15 && x <= 10 &&
        abs(x / 100 - estado$tendencia) > 1e-12) {
      estado$tendencia <- x / 100; estado$nombre <- "manual"
    }
  }, ignoreInit = TRUE)
  observeEvent(input$utilidad_pct, {
    x <- input$utilidad_pct
    if (is.numeric(x) && length(x) == 1 && is.finite(x) && x >= 0 && x <= 20 &&
        abs(x / 100 - estado$utilidad) > 1e-12) {
      estado$utilidad <- x / 100; estado$nombre <- "manual"
    }
  }, ignoreInit = TRUE)
  observeEvent(input$mapa_click, {
    xy <- input$mapa_click
    if (length(xy$x) == 1 && length(xy$y) == 1 && all(is.finite(c(xy$x, xy$y))))
      seleccionar(max(-.15, min(.10, xy$x / 100)), max(0, min(.20, xy$y / 100)), "manual")
  })
  observeEvent(input$pasar, {
    updateNumericInput(session, "prima_objetivo", value = actual()$prima_comercial)
    updateTabsetPanel(session, "menu", selected = "Cotizador")
  })
  observeEvent(input$copiar_prima, updateNumericInput(session, "prima_objetivo", value = actual()$prima_comercial))
  nombre_actual <- reactive(if (estado$nombre == "manual") "Sensibilidad manual" else unname(nombres[estado$nombre]))
  output$nombre_activo <- renderUI(p(class = "pill", nombre_actual()))
  output$aviso_controles <- renderUI({
    valido <- function(x, minimo, maximo) is.numeric(x) && length(x) == 1 && is.finite(x) && x >= minimo && x <= maximo
    if (!valido(input$tendencia, -15, 10) || !valido(input$utilidad_pct, 0, 20))
      div(class = "reading warning", "Ingrese tendencia de -15% a 10% y utilidad de 0% a 20%. Se mantiene la última selección válida.")
  })
  output$detalle_gasto <- renderUI({
    g <- gasto_actual()
    div(class = "expense-reading",
      p(class = "note", "Gasto inicial: ", strong(money(g$base)), " · Factor: ", strong(numero(g$factor, 6))),
      p("Gasto fijo proyectado: ", strong(money(g$proyectado))))
  })
  output$prima <- renderText(money(actual()$prima_comercial))
  output$variacion <- renderText(pct(actual()$prima_comercial / referencia$prima_comercial - 1))
  output$costo <- renderText(money(actual()$prima_pura))
  output$tabla_escenarios <- renderTable({
    es <- escenarios_actuales()
    data.frame(Escenario = unname(nombres),
      `Tendencia prospectiva` = vapply(es, function(e) pct(e$parametros$t_pros, 6), character(1)),
      `Utilidad / prima` = vapply(es, function(e) pct(e$parametros$utilidad), character(1)),
      `Gasto fijo proyectado` = vapply(es, function(e) money(e$parametros$gasto_fijo), character(1)),
      `Prima / exposición` = vapply(es, function(e) money(e$prima_comercial), character(1)),
      `Cambio / base inicial` = vapply(es, function(e) pct(e$prima_comercial / referencia$prima_comercial - 1), character(1)), check.names = FALSE)
  }, striped = TRUE, rownames = FALSE)
  output$mapa <- renderPlot({
    tendencias <- seq(-.15, .10, length.out = 101); utilidades <- seq(0, .20, length.out = 51)
    costos <- referencia$costo_ultimo_homologado / referencia$exposiciones *
      (1 + tendencias)^referencia$horizonte * (1 + constants_BASE$ulae)
    z <- outer(costos + gasto_actual()$proyectado, 1 - constants_BASE$gasto_variable - utilidades, "/")
    ancho <- session$clientData$output_mapa_width
    estrecho <- is.numeric(ancho) && length(ancho) == 1L && is.finite(ancho) && ancho < 480
    par(mar = c(if (estrecho) 5.2 else 4.5, 4.5, 1, 1), family = "sans", fg = "#17364b",
        col.axis = "#60727e", cex.lab = if (estrecho) .8 else 1, cex.axis = if (estrecho) .85 else 1)
    image(tendencias * 100, utilidades * 100, z, col = hcl.colors(40, "YlGnBu"),
      xlab = if (estrecho) "Tendencia prospectiva\nanual (%)" else "Tendencia prospectiva anual (%)",
      ylab = "Utilidad sobre prima (%)")
    contour(tendencias * 100, utilidades * 100, z, add = TRUE, col = "#24475a", cex = .8)
    points(100 * estado$tendencia, 100 * estado$utilidad, pch = 21, bg = "#b76c47", col = "white", cex = 1.8, lwd = 1.5)
  }, res = 110)
  inverso <- reactive({
    input$evaluar_prima
    a <- actual()
    tryCatch(cotizar_inverso(input$prima_objetivo, a$prima_pura,
      a$parametros$gasto_fijo, a$parametros$gasto_variable, a$parametros$utilidad), error = lectura_error)
  })
  output$contexto_inverso <- renderUI(p(strong(nombre_actual()), " · Prima indicada: ",
    strong(money(actual()$prima_comercial)), " · Utilidad objetivo: ", strong(pct(estado$utilidad)),
    " · Prima pura con ULAE: ", strong(money(actual()$prima_pura)),
    " · Gasto fijo proyectado: ", strong(money(actual()$parametros$gasto_fijo)), " por exposición."))
  output$margen <- renderText(pct(inverso()$margen))
  output$reduccion <- renderText(if (inverso()$viable) money(inverso()$reduccion) else "Objetivo inviable")
  output$reduccion_pct <- renderText(if (inverso()$viable) pct(inverso()$proporcion) else "No factible")
  output$conclusion_inversa <- renderUI({
    r <- inverso()
    if (!r$viable) div(class = "reading warning", p(strong("Objetivo inviable con costo de siniestros cero. "),
      "Prima mínima en esa condición: ", money(r$prima_minima_sin_costo), " por exposición."))
    else if (r$reduccion > 1e-8) div(class = "reading", p("Para alcanzar ", strong(pct(estado$utilidad)),
      " de utilidad, la meta es reducir ", strong(pct(r$proporcion)), " del costo esperado con ULAE."))
    else div(class = "reading", p("El margen alcanza el objetivo de ",
      strong(pct(estado$utilidad)), ". No se requiere reducción de costo."))
  })
  output$presupuesto <- renderTable({
    r <- inverso(); p <- actual()$parametros
    data.frame(Concepto = c("Prima objetivo", "Gasto variable sobre prima", "Gasto fijo proyectado", "Utilidad objetivo en pesos",
      "Costo de siniestros con ULAE admisible", "Costo actual con ULAE"),
      `Por exposición` = vapply(c(r$prima_objetivo, r$prima_objetivo * p$gasto_variable, p$gasto_fijo,
        r$prima_objetivo * p$utilidad, r$costo_admisible, actual()$prima_pura), money, character(1)), check.names = FALSE)
  }, striped = TRUE, rownames = FALSE)
  contractual <- reactive({
    a <- actual(); p <- a$parametros
    tryCatch(ejemplo_prima_pura(a$prima_pura, input$deducible_pp, input$coaseguro_pct / 100,
      p$gasto_fijo, p$gasto_variable, p$utilidad), error = lectura_error)
  })
  output$contexto_contractual <- renderUI(p(strong(nombre_actual()),
    " · Prima pura con ULAE: ", strong(money(actual()$prima_pura)),
    " · Utilidad objetivo: ", strong(pct(estado$utilidad)),
    " · Gasto fijo proyectado: ", strong(money(actual()$parametros$gasto_fijo)), " por exposición."))
  output$pp_contractual <- renderText(money(contractual()$nueva))
  output$reduccion_contractual <- renderText(money(contractual()$reduccion))
  output$prima_contractual <- renderText(money(contractual()$prima_nueva))
  output$tabla_contractual <- renderTable({
    r <- contractual()
    data.frame(Concepto = c("Prima pura con ULAE inicial", "Ajuste efectivo supuesto por deducible",
      "Prima pura después del ajuste", "Participación supuesta del asegurado sobre el remanente",
      "Prima pura con ULAE ajustada", "Gasto fijo proyectado", "Prima comercial sin ajuste", "Prima comercial ilustrativa"),
      `Por exposición` = vapply(c(r$prima_pura, r$ajuste_efectivo, r$tras_ajuste, r$coaseguro_monto,
        r$nueva, r$fijo, r$prima_inicial, r$prima_nueva), money, character(1)), check.names = FALSE)
  }, striped = TRUE, rownames = FALSE)
}

# 5. CONTROLES REPRODUCIBLES INTEGRADOS
# Se ejecutan antes de iniciar; no leen ni escriben archivos.
verificar_cotizador <- function() {
  cerca <- function(x, y) isTRUE(all(abs(x - y) < 1e-7))
  e <- escenarios_predeterminados(datos)
  stopifnot(
    cerca(sum(datos$exposiciones), 613.05),
    cerca(e$base$horizonte, 1141 / 365),
    cerca(vapply(e, function(x) x$prima_comercial, numeric(1)),
          c(4868.68411238618, 5293.55118378069, 5186.29314317126, 5638.87645485641)),
    cerca(e$base$prima_pura, 3925.24086646809),
    cerca(e$ambas$prima_pura, 4272.127284289069)
  )
  p <- e$ambas$parametros
  r <- cotizar_inverso(5400, e$ambas$prima_pura, p$gasto_fijo, p$gasto_variable, .10)
  stopifnot(cerca(r$margen, .06609464117905106),
            cerca(r$reduccion, 183.08893763312426))
  inviable <- cotizar_inverso(1, e$ambas$prima_pura, p$gasto_fijo, p$gasto_variable, .10)
  stopifnot(!inviable$viable, is.na(inviable$proporcion))
  g <- proyectar_gasto_fijo(p$gasto_fijo, .1)
  stopifnot(cerca(g$proyectado, p$gasto_fijo * 1.1),
            cerca(proyectar_gasto_fijo(p$gasto_fijo, 0)$proyectado, p$gasto_fijo))
  stopifnot(cerca(proyectar_gasto_fijo(p$gasto_fijo, .1, 2)$proyectado, p$gasto_fijo * 1.21),
            cerca(proyectar_gasto_fijo(p$gasto_fijo, .1, 0)$proyectado, p$gasto_fijo))
  con_gasto <- calcular_modelo(list(gasto_fijo = g$proyectado), datos)
  stopifnot(cerca(con_gasto$prima_comercial - e$base$prima_comercial,
                  (g$proyectado - p$gasto_fijo) / e$base$rsp),
            cerca(con_gasto$prima_pura, e$base$prima_pura))
  z <- ejemplo_prima_pura(e$base$prima_pura, 1000, .1, g$proyectado, p$gasto_variable, .05)
  stopifnot(cerca(z$prima_pura, z$ajuste_efectivo + z$coaseguro_monto + z$nueva),
            cerca(z$prima_nueva * e$base$rsp - g$proyectado, z$nueva))
  cero <- ejemplo_prima_pura(e$base$prima_pura, 0, 0, p$gasto_fijo, p$gasto_variable, .05)
  stopifnot(cerca(cero$prima_nueva, e$base$prima_comercial))
  tope <- ejemplo_prima_pura(e$base$prima_pura, 100000, .5, p$gasto_fijo, p$gasto_variable, .05)
  stopifnot(cerca(tope$nueva, 0), cerca(tope$prima_nueva, p$gasto_fijo / e$base$rsp))
  invisible(TRUE)
}
verificar_cotizador()

# 6. INICIAR LA MISMA APLICACIÓN SHINY DESDE ESTE ÚNICO SCRIPT
app <- shinyApp(ui, server)
# --verificar sirve para comprobar el script sin iniciar un servidor.
# Uso opcional en terminal: Rscript Cotizador_LaPals.R --verificar
if ("--verificar" %in% commandArgs(trailingOnly = TRUE)) {
  message("Controles integrados aprobados: escenarios, gasto fijo, cotizador y ejemplo contractual.")
} else {
  message(paste0("Cotizador LaPals: http://127.0.0.1:", puerto,
                 " | Para detenerlo: Stop o Ctrl+C."))
  shiny::runApp(app, host = "127.0.0.1", port = puerto,
                launch.browser = interactive())
}
