# =============================================================
# Asignador de pares evaluadores — v6 (afinidad + experiencia)
# Autor: Q-Alid
# Fecha: 2025-11-04
# Descripción:
#   - Limpia y normaliza datos de proyectos y evaluadores
#   - Calcula afinidad texto-a-texto con pesos configurables
#   - Bloquea autoevaluación (IP no se evalúa a sí mismo) y ganchos para más bloqueos
#   - Optimización lexicográfica en 2 etapas:
#       (1) Max afinidad total
#       (2) Entre soluciones óptimas, max # de evaluadores con experiencia
#   - (Opcional) Regla dura: ≥1 evaluador con experiencia por proyecto
#   - Exporta resultados, diagnósticos y distribuciones
# Requisitos: readxl, writexl, dplyr, tidyr, stringr, lpSolve, purrr, tibble, glue, cli
# =============================================================

suppressPackageStartupMessages({
  library(readxl); library(writexl); library(dplyr); library(tidyr)
  library(stringr); library(lpSolve); library(purrr); library(tibble)
  library(glue); library(cli)
})

# ====================== CONFIGURACIÓN =========================
CFG <- list(
  # Rutas de entrada/salida
  archivo_proyectos   = "C:\\Users\\jorge.romero.c\\Downloads\\Reporte de proyectos ampliado.xlsx",
  archivo_evaluadores = "C:\\Users\\jorge.romero.c\\Downloads\\Lista de pares evaluadores - Convocatorias de investigación del sistema UNIMINUTO 2025.xlsx",
  hoja_proyectos      = "PasanAEvaluacion",
  hoja_evaluadores    = "Lista de Pares Evaluadores",
  salida_xlsx         = "Asignacion_Pares_v6.xlsx",
  
  # Parámetros del modelo
  N_EVAL_POR_PROY     = 2L,
  TOK_MIN_LEN         = 3L,     # ↓ antes 4; mejora recall
  UMBRAL_SCORE_BAJO   = 0,
  require_experienced_per_project = TRUE,
  
  # Filtros geográficos
  filtro_geo = list(
    solo_colombia = TRUE
  ),
  
  # Pesos del score de afinidad
  pesos = list(
    pk=3, area=2, linea=2, resumen=1, nombre=1,
    cine=2, areae=2, gran=1,
    bonus_tipo=5
  ),
  
  # Pesos geográficos (nuevos)
  pesos_geo = list(
    ciudad = 2,
    depto  = 1
  ),
  
  # Reglas de bloqueo
  reglas_bloqueo = list(
    bloquear_autoevaluacion = TRUE,
    bloquear_misma_institucion = FALSE
  )
)

# ====================== UTILIDADES ============================
`%||%` <- function(a,b) if (is.null(a) || length(a)==0) b else a

# --- Quitar acentos (NUEVO) ---
quitar_acentos <- function(x){
  chartr("áéíóúÁÉÍÓÚäëïöüÄËÏÖÜñÑ", "aeiouAEIOUaeiouAEIOUnN", x)
}

# Base: minúsculas + sin acentos + limpieza de símbolos
limpiar_texto_base <- function(x){
  x %>%
    stringr::str_to_lower() %>%
    quitar_acentos() %>%                                   # << NUEVO
    stringr::str_replace_all("[^a-z0-9\\n\\r\\t\\s]", " ") %>%
    stringr::str_squish()
}

# Tokenizar con longitud mínima configurable
limpiar_texto <- function(x, tok_min_len = CFG$TOK_MIN_LEN){
  x <- limpiar_texto_base(x %||% "")
  toks <- unlist(strsplit(x, "\\s+"))
  toks <- toks[nchar(toks) >= tok_min_len]
  unique(toks)
}

norm_si_no <- function(x){
  x <- str_to_lower(str_squish(as.character(x)))
  case_when(str_detect(x, "s[ií]") ~ "si",
            str_detect(x, "no")    ~ "no",
            TRUE ~ NA_character_)
}

extraer_num <- function(x){
  suppressWarnings(as.numeric(str_extract(as.character(x), "\\d+")))
}

norm_tipo_proyecto <- function(x){
  x <- str_to_lower(str_squish(as.character(x)))
  case_when(
    str_detect(x, "básic|basica|básica|basic") ~ "investigacion_basica",
    str_detect(x, "aplicad")                   ~ "investigacion_aplicada",
    str_detect(x, "creaci[oó]n")               ~ "investigacion_creacion",
    str_detect(x, "desarrollo tecnol")         ~ "desarrollo_tecnologico",
    TRUE ~ "otro"
  )
}

norm_interes_evaluador <- function(x){
  x <- str_to_lower(str_squish(as.character(x)))
  if (is.na(x) || x=="") return(character(0))
  partes <- unlist(strsplit(x, "[;,:]+"))
  partes <- str_squish(partes)
  etiquetas <- character(0)
  for (p in partes){
    if (str_detect(p, "básic|basica|básica|basic")) etiquetas <- c(etiquetas, "investigacion_basica")
    if (str_detect(p, "aplicad"))                   etiquetas <- c(etiquetas, "investigacion_aplicada")
    if (str_detect(p, "creaci[oó]n"))               etiquetas <- c(etiquetas, "investigacion_creacion")
    if (str_detect(p, "desarrollo tecnol"))         etiquetas <- c(etiquetas, "desarrollo_tecnologico")
    if (str_detect(p, "innovaci[oó]n"))             etiquetas <- c(etiquetas, "innovacion")
  }
  unique(etiquetas)
}

norm_name <- function(x) str_squish(str_to_lower(as.character(x)))
norm_pais <- function(x){
  x <- str_to_lower(str_squish(as.character(x)))
  x <- quitar_acentos(x)
  x
}

# --- Diccionario de sinónimos (LIGERO, NUEVO) ---
SINONIMOS <- list(
  administracion = c("gestion","gerencia","management","negocios","empresarial","empresas"),
  educacion      = c("pedagogia","didactica","infancias","escuela","docencia"),
  economia       = c("finanzas","economico","economica","financiera","microfinanzas"),
  contabilidad   = c("tributaria","tributos","impuestos","fiscal"),
  social         = c("sociedad","comunidad","colectivo","inclusion","equidad"),
  trabajo        = c("laboral","ocupacional"),
  violencia      = c("agresion","maltrato"),
  innovacion     = c("innovaciones","innovadora","innovador")
)

expandir_sinonimos <- function(tokens, dic=SINONIMOS){
  if (length(tokens)==0) return(tokens)
  add <- unlist(lapply(tokens, function(tk){
    dic[[tk]] %||% character(0)
  }))
  unique(c(tokens, add))
}

# ====================== CARGA DE DATOS ========================
cli_h1("Cargando datos")
proyectos <- read_excel(CFG$archivo_proyectos, sheet = CFG$hoja_proyectos) %>%
  select(
    Id_Proyecto = Id_Proyecto,
    Tipo_de_proyecto = `Tipo de proyecto`,
    Nombre_del_proyecto = `Nombre del proyecto`,
    Palabras_Clave = `Palabras Clave`,
    Area_conocimiento = `Área de conocimiento`,
    Linea_institucional = `Línea de investigación institucional`,
    Resumen = `Resumen del proyecto`,
    Investigador_principal = `Investigador principal`,
    Lugares_ejecucion = `Lista de lugares de ejecución`   # << NUEVO para geografía
  ) %>%
  mutate(
    Id_Proyecto = as.character(Id_Proyecto),
    Tipo_norm   = norm_tipo_proyecto(Tipo_de_proyecto),
    TextoProyecto = paste(Nombre_del_proyecto, Palabras_Clave, Area_conocimiento,
                          Linea_institucional, Resumen, sep = " ")
  )

stopifnot(!anyDuplicated(proyectos$Id_Proyecto))

raw_eval <- read_excel(CFG$archivo_evaluadores, sheet = CFG$hoja_evaluadores)

col_exp <- names(raw_eval)[str_detect(names(raw_eval), regex("^¿?Usted ha cumplido el rol de par evaluador", TRUE))]
col_wil <- names(raw_eval)[str_detect(names(raw_eval), regex("^¿?Cu[aá]ntos proyectos de investigaci[oó]n est[aá] dispuesto a evaluar", TRUE))]
col_int <- names(raw_eval)[str_detect(names(raw_eval), regex("^¿?Qu[eé] tipo de proyectos de investigaci[oó]n le interesar[ií]a evaluar", TRUE))]
# columna (opcional) de institución si existe con cualquier redacción razonable
col_inst <- names(raw_eval)[str_detect(names(raw_eval), regex("instituci[oó]n.*pertenece|instituci[oó]n", TRUE))][1]
if (length(col_inst) == 0 || is.na(col_inst)) col_inst <- NA_character_

stopifnot(length(col_exp)==1, length(col_wil)==1)
cli_alert_success(glue("Col. experiencia: {col_exp} | Col. voluntad: {col_wil} | Col. interés: {length(col_int)}"))

# normaliza nombres del Excel (elimina NBSP y espacios extra)
names(raw_eval) <- names(raw_eval) |>
  stringr::str_replace_all("\u00A0", " ") |>
  stringr::str_squish()

# Ensamble y normalización base de evaluadores
evaluadores <- raw_eval %>%
  transmute(
    Cedula = as.character(`Número de documento de identidad (Diligenciar sin puntos)`),
    Nombre = `Nombre completo`,
    Correo = `Correo electrónico2`,
    Ciudad = `Ciudad/Municipio de residencia` %||% NA_character_,
    Departamento = `Departamento` %||% NA_character_,
    Pais = `País` %||% NA_character_,
    Exp_Par = .data[[col_exp]],
    Dispuesto = .data[[col_wil]],
    Interes_raw = if (length(col_int)==1) .data[[col_int]] else NA_character_,
    Area_CINE = `De acuerdo a la clasificación CINE, seleccione la opción que considera es la que sea alinea a su experticia.`,
    Area_Conocimiento = `De acuerdo a las siguientes áreas de conocimiento, seleccione la opción que considera que se alinea a su área de experticia.`,
    Gran_Area = `De acuerdo a las siguientes grandes áreas de conocimiento, indique la que considere es de su conocimiento y experticia.`,
    Institucion = if (!is.na(col_inst)) .data[[col_inst]] else NA_character_
  ) %>%
  mutate(
    Cedula = str_replace_all(Cedula, "[\\.\\s]", "") %>% str_squish(),
    Exp_Par_norm = norm_si_no(Exp_Par),
    Fue_Par_Antes = case_when(
      Exp_Par_norm == "si" ~ "Sí",
      Exp_Par_norm == "no" ~ "No",
      TRUE ~ NA_character_
    ),
    CapacidadBase = case_when(Exp_Par_norm=="si" ~ 10L,
                              Exp_Par_norm=="no" ~ 5L,
                              TRUE ~ 5L),
    CapacidadDeclarada = coalesce(extraer_num(Dispuesto), CapacidadBase),
    CapacidadMax = pmin(CapacidadBase, CapacidadDeclarada) %>% pmax(0L),
    Interes_norm = purrr::map(Interes_raw, norm_interes_evaluador),
    Pais_norm = norm_pais(Pais)
  ) %>%
  filter(!is.na(Cedula) & Cedula!="")

# Deduplicación por cédula
evaluadores_clean <- evaluadores %>%
  arrange(desc(CapacidadMax)) %>%
  group_by(Cedula) %>%
  summarise(
    across(
      c(Nombre, Correo, Ciudad, Departamento, Pais, Pais_norm,
        Area_CINE, Area_Conocimiento, Gran_Area, Institucion),
      ~ first(na.omit(.x))
    ),
    CapacidadMax   = max(as.integer(CapacidadMax %||% 0L), na.rm = TRUE),
    Fue_Par_Antes  = first(na.omit(Fue_Par_Antes)),
    Interes_norm   = list(unique(unlist(Interes_norm))),
    .groups = "drop"
  ) %>%
  mutate(
    CapacidadMax      = ifelse(is.finite(CapacidadMax), CapacidadMax, 0L),
    TextoExpert       = paste(Area_CINE, Area_Conocimiento, Gran_Area, sep = " "),
    Es_Experimentado  = as.integer(Fue_Par_Antes == "Sí")
  ) %>%
  {
    if (isTRUE(CFG$filtro_geo$solo_colombia)) dplyr::filter(., Pais_norm == "colombia") else .
  }

# ====================== TOKENIZACIÓN ==========================
cli_h1("Tokenizando campos relevantes")
proj_ids <- proyectos$Id_Proyecto
eval_ids <- evaluadores_clean$Cedula

# --- Proyectos con SINÓNIMOS ---
pk    <- setNames(lapply(proyectos$Palabras_Clave,       function(z) expandir_sinonimos(limpiar_texto(z))), proj_ids)
area  <- setNames(lapply(proyectos$Area_conocimiento,     function(z) expandir_sinonimos(limpiar_texto(z))), proj_ids)
linea <- setNames(lapply(proyectos$Linea_institucional,   function(z) expandir_sinonimos(limpiar_texto(z))), proj_ids)
res   <- setNames(lapply(proyectos$Resumen,               function(z) expandir_sinonimos(limpiar_texto(z))), proj_ids)
namep <- setNames(lapply(proyectos$Nombre_del_proyecto,   function(z) expandir_sinonimos(limpiar_texto(z))), proj_ids)

# --- Evaluadores con SINÓNIMOS ---
cine  <- setNames(lapply(evaluadores_clean$Area_CINE,         function(z) expandir_sinonimos(limpiar_texto(z))), eval_ids)
areae <- setNames(lapply(evaluadores_clean$Area_Conocimiento, function(z) expandir_sinonimos(limpiar_texto(z))), eval_ids)
gran  <- setNames(lapply(evaluadores_clean$Gran_Area,         function(z) expandir_sinonimos(limpiar_texto(z))), eval_ids)

# --- Geografía (NUEVO) ---
extraer_lugares <- function(x){
  z <- limpiar_texto_base(x %||% "")
  toks <- unlist(strsplit(z, "[,\\n\\r\\t%]+"))
  toks <- str_squish(toks)
  toks <- toks[nchar(toks) >= 3]
  unique(toks)
}
lugares_proj <- setNames(lapply(proyectos$Lugares_ejecucion, extraer_lugares), proj_ids)

eval_ciudad <- setNames(lapply(evaluadores_clean$Ciudad,        limpiar_texto), eval_ids)
eval_depto  <- setNames(lapply(evaluadores_clean$Departamento,  limpiar_texto), eval_ids)

# ====================== SCORE PONDERADO =======================
cli_h1("Construyendo matriz de afinidades")
w <- CFG$pesos
wg <- CFG$pesos_geo
bonus_tipo <- w$bonus_tipo %||% 0

inter_w <- function(a, b, w) if (length(a)>0 && length(b)>0) length(intersect(a,b))*w else 0

S <- matrix(0, nrow = length(proj_ids), ncol = length(eval_ids), dimnames = list(proj_ids, eval_ids))

for (i in seq_along(proj_ids)){
  pid <- proj_ids[i]
  for (j in seq_along(eval_ids)){
    eid <- eval_ids[j]
    sc <- 0
    # Texto vs expertise
    sc <- sc + inter_w(pk[[pid]],    cine[[eid]],  w$pk)
    sc <- sc + inter_w(pk[[pid]],    areae[[eid]], w$pk)
    sc <- sc + inter_w(pk[[pid]],    gran[[eid]],  w$pk)
    
    sc <- sc + inter_w(area[[pid]],  cine[[eid]],  w$area)
    sc <- sc + inter_w(area[[pid]],  areae[[eid]], w$area)
    sc <- sc + inter_w(area[[pid]],  gran[[eid]],  w$area)
    
    sc <- sc + inter_w(linea[[pid]], cine[[eid]],  w$linea)
    sc <- sc + inter_w(linea[[pid]], areae[[eid]], w$linea)
    sc <- sc + inter_w(linea[[pid]], gran[[eid]],  w$linea)
    
    sc <- sc + inter_w(res[[pid]],   cine[[eid]],  w$resumen)
    sc <- sc + inter_w(res[[pid]],   areae[[eid]], w$resumen)
    sc <- sc + inter_w(res[[pid]],   gran[[eid]],  w$resumen)
    
    sc <- sc + inter_w(namep[[pid]], cine[[eid]],  w$nombre)
    sc <- sc + inter_w(namep[[pid]], areae[[eid]], w$nombre)
    sc <- sc + inter_w(namep[[pid]], gran[[eid]],  w$nombre)
    
    # Intereses declarados del evaluador
    tipo <- proyectos$Tipo_norm[proyectos$Id_Proyecto==pid]
    ints <- evaluadores_clean$Interes_norm[[which(eval_ids==eid)]]
    if (length(ints)>0 && tipo %in% ints) sc <- sc + bonus_tipo
    
    # Bonus geográfico (NUEVO)
    if (length(lugares_proj[[pid]])>0){
      sc <- sc + inter_w(lugares_proj[[pid]], eval_ciudad[[eid]], wg$ciudad)
      sc <- sc + inter_w(lugares_proj[[pid]], eval_depto[[eid]],  wg$depto)
    }
    
    S[i,j] <- sc
  }
}

# ====================== BLOQUEOS ==============================
cli_h1("Aplicando reglas de bloqueo")
if (isTRUE(CFG$reglas_bloqueo$bloquear_autoevaluacion)){
  ip_map <- proyectos %>% transmute(Id_Proyecto, IP_norm = norm_name(Investigador_principal))
  eval_map <- evaluadores_clean %>% transmute(Cedula, Nombre_norm = norm_name(Nombre))
  for (k in seq_len(nrow(ip_map))){
    if (is.na(ip_map$IP_norm[k]) || ip_map$IP_norm[k]=="") next
    mismos <- eval_map$Cedula[eval_map$Nombre_norm == ip_map$IP_norm[k]]
    if (length(mismos)) S[proj_ids==ip_map$Id_Proyecto[k], colnames(S) %in% mismos] <- -1e6
  }
}

if (isTRUE(CFG$reglas_bloqueo$bloquear_misma_institucion) && "Institucion" %in% names(evaluadores_clean)){
  inst_proj_col <- NULL # define aquí el nombre de la columna de institución del IP en 'proyectos' si existe
  if (!is.null(inst_proj_col) && inst_proj_col %in% names(proyectos)){
    pj_inst <- proyectos[[inst_proj_col]] %||% NA_character_
    for (i in seq_along(proj_ids)){
      pinst <- pj_inst[i]
      if (is.na(pinst) || pinst=="") next
      mismos <- evaluadores_clean$Cedula[norm_name(evaluadores_clean$Institucion) == norm_name(pinst)]
      if (length(mismos)) S[i, colnames(S) %in% mismos] <- -1e6
    }
  }
}

# ====================== FACTIBILIDAD ==========================
cli_h1("Chequeando factibilidad")
cap_por_inv <- evaluadores_clean$CapacidadMax
cap_total <- sum(cap_por_inv, na.rm = TRUE)
necesaria  <- CFG$N_EVAL_POR_PROY * nrow(proyectos)
cli_alert_info(glue("Capacidad total = {cap_total} | Necesaria = {necesaria}"))
if (cap_total < necesaria) cli_alert_warning("Capacidad total < necesaria. Considera subir capacidades o invitar más pares.")

stopifnot(identical(colnames(S), evaluadores_clean$Cedula))
stopifnot(length(cap_por_inv) == ncol(S))
stopifnot(!any(is.na(cap_por_inv)))

# ====================== OPTIMIZACIÓN (LEXICOGRÁFICA) ==========
cli_h1("Resolviendo asignación óptima (lexicográfica)")
P <- nrow(S); I <- ncol(S)

# --- Piso blando (NUEVO) ---
S_MIN  <- 1       # todo lo <1 recibe penalización
PENAL  <- -100    # penalización "fuerte pero no infinita"
S_soft <- S
S_soft[S_soft < S_MIN] <- PENAL

obj1 <- as.vector(t(S_soft))  # etapa 1: maximizar afinidad total suavizada

# Restricción por proyecto (=N)
A_proj <- do.call(rbind, lapply(1:P, function(p){ row <- rep(0, P*I); row[((p-1)*I+1):(p*I)] <- 1; row }))
b_proj <- rep(CFG$N_EVAL_POR_PROY, P); dir_proj <- rep("=", P)

# Restricción por evaluador (capacidad)
A_inv <- do.call(rbind, lapply(1:I, function(i){ row <- rep(0, P*I); row[i + (0:(P-1))*I] <- 1; row }))
b_inv <- cap_por_inv; dir_inv <- rep("<=", I)

# Regla dura: ≥1 experimentado por proyecto (opcional)
exp_flag <- evaluadores_clean$Es_Experimentado  # largo I
A <- rbind(A_proj, A_inv); b <- c(b_proj, b_inv); dir <- c(dir_proj, dir_inv)
if (isTRUE(CFG$require_experienced_per_project)){
  A_exp_proj <- do.call(rbind, lapply(1:P, function(p){
    row <- rep(0, P*I); idx <- ((p-1)*I + 1):(p*I); row[idx] <- exp_flag; row
  }))
  A <- rbind(A, A_exp_proj)
  b <- c(b, rep(1, P))
  dir <- c(dir, rep(">=", P))
}

# ---- Etapa 1: max afinidad ----
sol1 <- lp("max", objective.in = obj1, const.mat = A, const.dir = dir, const.rhs = b, all.bin = TRUE)
if (sol1$status != 0) stop("No hay solución factible (revisa capacidades, N_EVAL_POR_PROY o regla de experiencia).")
X1 <- matrix(sol1$solution, nrow = P, ncol = I, byrow = TRUE, dimnames = list(rownames(S_soft), colnames(S_soft)))
opt1 <- sum(S_soft * X1)

# ---- Etapa 2: con afinidad fija, max # experimentados ----
E <- matrix(rep(exp_flag, each = P), nrow = P, ncol = I, byrow = FALSE)
obj2 <- as.vector(t(E))
A2 <- rbind(A, obj1)  # añadimos restricción de afinidad exacta (con S_soft)
b2 <- c(b, opt1)
dir2 <- c(dir, "=")
sol2 <- lp("max", objective.in = obj2, const.mat = A2, const.dir = dir2, const.rhs = b2, all.bin = TRUE)

if (sol2$status == 0){
  X <- matrix(sol2$solution, nrow = P, ncol = I, byrow = TRUE, dimnames = list(rownames(S_soft), colnames(S_soft)))
} else {
  warning("No se encontró solución lexicográfica; se conserva la de máxima afinidad.")
  X <- X1
}

# ====================== SALIDAS PRINCIPALES ===================
cli_h1("Construyendo reportes")

asignaciones <- which(X==1, arr.ind = TRUE) %>%
  as.data.frame() %>%
  transmute(
    Id_Proyecto = rownames(X)[row],
    Cedula      = colnames(X)[col],
    Score       = S[cbind(row, col)]
  ) %>%
  left_join(proyectos %>% select(Id_Proyecto, Nombre_del_proyecto), by = "Id_Proyecto") %>%
  left_join(evaluadores_clean %>% select(Cedula, Nombre, Correo, Ciudad, Departamento, Pais, CapacidadMax, Fue_Par_Antes, Es_Experimentado), by = "Cedula") %>%
  arrange(Id_Proyecto, desc(Score))

asignaciones_ordenadas <- asignaciones %>%
  group_by(Id_Proyecto) %>% arrange(desc(Score), .by_group = TRUE) %>% mutate(rn = row_number()) %>% ungroup()

chk <- asignaciones_ordenadas %>% count(Id_Proyecto) %>% filter(n != CFG$N_EVAL_POR_PROY)
if (nrow(chk) > 0) cli_alert_warning("Hay proyectos sin el número requerido de evaluadores. Revisa factibilidad.")

cols_eval <- c("Cedula","Nombre","Correo","Ciudad","Departamento","Pais","Score","CapacidadMax","Fue_Par_Antes","Es_Experimentado")

# --- Bloque de columnas que queremos mostrar (proyecto y evaluadores) ---
proj_cols <- c(
  "Id_Proyecto",
  "Nombre_del_proyecto",
  "Tipo_de_proyecto",         # opcional: comenta si no lo quieres
  "Area_conocimiento",        # opcional
  "Linea_institucional"       # opcional
)

eval_cols <- c(
  "Nombre", "Cedula", "Correo",
  "Ciudad", "Departamento", "Pais",
  "Score", "Es_Experimentado", "Fue_Par_Antes", "CapacidadMax"
)

# --- Volcamos a ancho y luego ordenamos en el orden: Proyecto -> Eval1 -> Eval2 ---
asignacion_wide <- asignaciones_ordenadas %>%
  select(Id_Proyecto, Nombre_del_proyecto, Tipo_de_proyecto = NULL, Area_conocimiento = NULL,
         Linea_institucional = NULL, rn, all_of(paste0(eval_cols))) %>%
  # Si en 'asignaciones' no tienes Tipo/Área/Línea, las tomamos de 'proyectos' al final (ver abajo)
  pivot_wider(
    names_from = rn,
    values_from = all_of(eval_cols),
    names_glue = "Eval{rn}_{.value}"
  ) %>%
  # Traemos (o re-traemos) las columnas del proyecto para asegurar que estén disponibles
  left_join(proyectos %>%
              select(Id_Proyecto, Nombre_del_proyecto, Tipo_de_proyecto,
                     Area_conocimiento, Linea_institucional),
            by = c("Id_Proyecto","Nombre_del_proyecto")) %>%
  # Orden definitivo: Proyecto -> Eval1 -> Eval2
  select(
    any_of(proj_cols),
    any_of(paste0("Eval1_", eval_cols)),
    any_of(paste0("Eval2_", eval_cols))
  ) %>%
  arrange(Id_Proyecto)

# --- Renombrado "bonito" de cabeceras ---
renombrar_pretty <- function(df){
  nm <- names(df)
  nm <- gsub("^Id_Proyecto$",            "Proyecto - ID", nm)
  nm <- gsub("^Nombre_del_proyecto$",    "Proyecto - Nombre", nm)
  nm <- gsub("^Tipo_de_proyecto$",       "Proyecto - Tipo", nm)
  nm <- gsub("^Area_conocimiento$",      "Proyecto - Área de conocimiento", nm)
  nm <- gsub("^Linea_institucional$",    "Proyecto - Línea institucional", nm)
  
  nm <- gsub("^Eval1_", "Evaluador 1 - ", nm)
  nm <- gsub("^Eval2_", "Evaluador 2 - ", nm)
  
  # Pulimos algunos nombres de campos de evaluador:
  nm <- gsub("Cedula$",            "Cédula", nm)
  nm <- gsub("Correo$",            "Correo", nm)
  nm <- gsub("Ciudad$",            "Ciudad", nm)
  nm <- gsub("Departamento$",      "Departamento", nm)
  nm <- gsub("Pais$",              "País", nm)
  nm <- gsub("Score$",             "Score afinidad", nm)
  nm <- gsub("Es_Experimentado$",  "¿Fue par antes? (Sí/No)", nm)
  nm <- gsub("Fue_Par_Antes$",     "Detalle experiencia", nm)
  nm <- gsub("CapacidadMax$",      "Capacidad máx.", nm)
  
  names(df) <- nm
  df
}

asignacion_wide <- renombrar_pretty(asignacion_wide)

# Resumen de carga por evaluador
Resumen_Carga <- asignaciones %>%
  count(Cedula, Nombre, name = "Proyectos_Asignados") %>%
  left_join(evaluadores_clean %>% select(Cedula, CapacidadMax, Fue_Par_Antes, Es_Experimentado), by = "Cedula") %>%
  mutate(Respeta_Capacidad = Proyectos_Asignados <= CapacidadMax) %>%
  arrange(desc(Proyectos_Asignados))

# Proyectos con baja afinidad (según umbral) DESPUÉS DEL RENAME
score_cols <- names(asignacion_wide)[
  grepl("^Eval\\d+_Score$", names(asignacion_wide)) |
    grepl("^Evaluador \\d+ - Score afinidad$", names(asignacion_wide))
]

Proyectos_Baja_Afinidad <- if (length(score_cols) == 0) {
  asignacion_wide %>%
    mutate(MaxScore = NA_real_) %>%
    filter(is.na(MaxScore) | MaxScore <= CFG$UMBRAL_SCORE_BAJO)
} else {
  asignacion_wide %>%
    rowwise() %>%
    mutate(MaxScore = max(c_across(all_of(score_cols)), na.rm = TRUE)) %>%
    ungroup() %>%
    filter(is.na(MaxScore) | MaxScore <= CFG$UMBRAL_SCORE_BAJO)
}

# ====================== DIAGNÓSTICOS TOP-K ====================
cli_h1("Calculando diagnósticos Top-K")
K_ALT <- 5
Score_long <- as.data.frame(as.table(S)) %>%
  transmute(Id_Proyecto = as.character(Var1), Cedula = as.character(Var2), Score = as.numeric(Freq)) %>%
  left_join(evaluadores_clean %>% select(Cedula, Nombre, Correo, Es_Experimentado), by = "Cedula")

TopK_por_proy <- Score_long %>%
  group_by(Id_Proyecto) %>%
  arrange(desc(Score), .by_group = TRUE) %>%
  mutate(rank_proy = row_number()) %>%
  filter(rank_proy <= (CFG$N_EVAL_POR_PROY + K_ALT)) %>%
  ungroup()

AsignadosN <- asignaciones %>%
  group_by(Id_Proyecto) %>%
  arrange(desc(Score), .by_group = TRUE) %>%
  slice_head(n = CFG$N_EVAL_POR_PROY) %>%
  mutate(tipo = "ASIGNADO") %>%
  ungroup()

Alt_no_asign <- TopK_por_proy %>%
  anti_join(AsignadosN %>% select(Id_Proyecto, Cedula), by=c("Id_Proyecto","Cedula")) %>%
  group_by(Id_Proyecto) %>%
  slice_head(n = K_ALT) %>%
  mutate(tipo = "ALTERNATIVA") %>%
  ungroup()

Diag_TopK <- bind_rows(
  AsignadosN %>% select(Id_Proyecto, Cedula, Score, tipo),
  Alt_no_asign %>% select(Id_Proyecto, Cedula, Score, tipo)
) %>%
  arrange(Id_Proyecto, desc(Score)) %>%
  group_by(Id_Proyecto) %>%
  mutate(
    MejorScore    = max(Score, na.rm = TRUE),
    SegundoMejor  = nth(sort(Score, decreasing=TRUE), 2, default = NA_real_),
    TercerMejor   = nth(sort(Score, decreasing=TRUE), 3, default = NA_real_),
    Margen_Top2_vs3 = (coalesce(MejorScore,0) + coalesce(SegundoMejor,0)) - coalesce(TercerMejor,0)
  ) %>%
  ungroup() %>%
  left_join(evaluadores_clean %>% select(Cedula, Nombre, Correo, CapacidadMax, Fue_Par_Antes, Es_Experimentado), by="Cedula") %>%
  arrange(Id_Proyecto, desc(Score))

# Distribución de scores por proyecto
Distribucion_Scores <- Score_long %>% group_by(Id_Proyecto) %>% summarise(
  Score_Max     = max(Score, na.rm = TRUE),
  Score_Q75     = quantile(Score, 0.75, na.rm = TRUE),
  Score_Mediana = median(Score, na.rm = TRUE),
  Score_Q25     = quantile(Score, 0.25, na.rm = TRUE)
)

# ====================== EXPORTAR ==============================
cli_h1("Exportando Excel")
wb <- list(
  Proyectos_con_N_Evaluadores = asignacion_wide,
  Resumen_Carga               = Resumen_Carga,
  Proyectos_Baja_Afinidad     = Proyectos_Baja_Afinidad,
  Diagnostico_TopK            = Diag_TopK,
  Distribucion_Scores         = Distribucion_Scores
)
write_xlsx(wb, CFG$salida_xlsx)
cli_alert_success(glue("Archivo generado: {CFG$salida_xlsx}"))

# ====================== NOTAS ================================
# - Ajusta SINONIMOS si ves dominios con vocabulario propio (p.ej. tributaria, emprendimiento).
# - Si el bonus geográfico pesa mucho/poco, toca CFG$pesos_geo.
# - Piso blando: baja PENAL a -50 o S_MIN a 0 si te deja demasiados sin opción.
# - Para semántica más rica, considerar TF-IDF/coseno (text2vec) en una v6.
