suppressPackageStartupMessages({
  library(tidyverse)
  library(readr)
  library(lubridate)
  library(janitor)
  library(stringi)
  library(scales)
  library(ggplot2)
  library(forcats)
})


BASE_DIR  <- "C:/Users/axeli/Documents/IPN/Sp_IPN/Mineria_de_datos/Practica5"
DATA_FILE <- file.path(BASE_DIR, "encuesta_empleados.csv")
OUT_DIR   <- file.path(BASE_DIR, "salidas")

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)


write_out <- function(obj, name) {
  readr::write_csv(obj, file.path(OUT_DIR, name))
}
save_plot <- function(plot, name, w = 8, h = 5, dpi = 150) {
  ggplot2::ggsave(filename = file.path(OUT_DIR, name), plot = plot, width = w, height = h, dpi = dpi)
}


find_col <- function(nms, patterns) {
  ix <- purrr::map_lgl(nms, ~ any(str_detect(.x, regex(paste(patterns, collapse="|"), ignore_case = TRUE))))
  which(ix)
}

minmax <- function(x) {
  if (is.numeric(x)) {
    rng <- range(x, na.rm = TRUE)
    if (diff(rng) == 0) return(rep(0, length(x)))
    return((x - rng[1]) / (rng[2] - rng[1]))
  } else {
    return(rep(NA_real_, length(x)))
  }
}


x <- tryCatch(read_csv(DATA_FILE, show_col_types = FALSE), error = function(e) NULL)
if (is.null(x)) x <- tryCatch(read_csv2(DATA_FILE, show_col_types = FALSE), error = function(e) NULL)
if (is.null(x)) x <- read_delim(DATA_FILE, delim = ";", show_col_types = FALSE, locale = locale(decimal_mark = ","))

stopifnot(!is.null(x))
x <- x |> clean_names()


write_out(tibble(columna = names(x)), "01_columnas_originales.csv")


nms <- names(x)
idx_salario      <- find_col(nms, c("^sal", "sueldo"))
idx_fecha        <- find_col(nms, c("fecha", "ingres"))
idx_horasextras  <- find_col(nms, c("horas?\\s*extras?", "hextra", "extra"))
idx_edad         <- find_col(nms, c("^edad$", "age"))
idx_departamento <- find_col(nms, c("depto", "depart", "area"))
idx_estatus      <- find_col(nms, c("estatus", "estado", "activo", "status"))
idx_idempleado   <- find_col(nms, c("empleado", "id", "folio", "clave"))
idx_puesto       <- find_col(nms, c("puesto", "cargo", "rol"))
idx_nombre       <- find_col(nms, c("nombre", "empleado"))

pick <- function(idx) if (length(idx)) nms[idx[1]] else NA_character_

col_salario      <- pick(idx_salario)
col_fecha        <- pick(idx_fecha)
col_horasextras  <- pick(idx_horasextras)
col_edad         <- pick(idx_edad)
col_departamento <- pick(idx_departamento)
col_estatus      <- pick(idx_estatus)
col_idempleado   <- pick(idx_idempleado)
col_puesto       <- pick(idx_puesto)
col_nombre       <- pick(idx_nombre)

map_cols <- tibble(
  campo_objetivo = c("Salario","FechaIngreso","HorasExtras","Edad","Departamento","Estatus","IdEmpleado","Puesto","Nombre"),
  columna_mapeada = c(col_salario,col_fecha,col_horasextras,col_edad,col_departamento,col_estatus,col_idempleado,col_puesto,col_nombre)
)
write_out(map_cols, "02_mapeo_columnas.csv")
print(map_cols)


df <- x |>
  mutate(across(where(is.character), ~ str_squish(str_trim(.x)))) |>
  mutate(across(where(is.character), ~ na_if(.x, "")))


if (!is.na(col_departamento)) {
  df <- df |> mutate("{col_departamento}" := str_to_title(.data[[col_departamento]]))
}
if (!is.na(col_puesto)) {
  df <- df |> mutate("{col_puesto}" := str_to_title(.data[[col_puesto]]))
}
if (!is.na(col_estatus)) {
  df <- df |>
    mutate("{col_estatus}" := str_to_lower(.data[[col_estatus]])) |>
    mutate("{col_estatus}" := dplyr::case_when(
      str_detect(.data[[col_estatus]], "act") ~ "Activo",
      str_detect(.data[[col_estatus]], "inac|baja") ~ "Inactivo",
      TRUE ~ str_to_title(.data[[col_estatus]])
    ))
}


if (!is.na(col_fecha)) {
  df <- df |>
    mutate("{col_fecha}" := coalesce(dmy(.data[[col_fecha]]),
                                     ymd(.data[[col_fecha]]),
                                     mdy(.data[[col_fecha]])))
}


na_summary <- df |> summarise(across(everything(), ~ sum(is.na(.))))
write_out(na_summary, "03_na_por_columna.csv")


if (!is.na(col_salario)) {
  df <- df |>
    mutate("{col_salario}" := str_replace_all(as.character(.data[[col_salario]]), "[,$]", ".")) |>
    mutate("{col_salario}" := str_replace_all(.data[[col_salario]], "(\\d)\\.(\\d{3})(\\D|$)", "\\1\\2\\3")) |>
    mutate("{col_salario}" := as.numeric(str_replace(.data[[col_salario]], ",", ".")))
}
if (!is.na(col_horasextras)) {
  df <- df |>
    mutate("{col_horasextras}" := str_to_lower(as.character(.data[[col_horasextras]]))) |>
    mutate("{col_horasextras}" := dplyr::case_when(
      .data[[col_horasextras]] %in% c("1","si","sí","true","t","y","yes","x") ~ 1,
      .data[[col_horasextras]] %in% c("0","no","false","f","n") ~ 0,
      str_detect(.data[[col_horasextras]], "si|sí|true|1|x") ~ 1,
      str_detect(.data[[col_horasextras]], "no|false|0") ~ 0,
      TRUE ~ suppressWarnings(as.numeric(.data[[col_horasextras]]))
    )) |>
    mutate("{col_horasextras}" := as.numeric(.data[[col_horasextras]]))
}
if (!is.na(col_edad)) {
  df <- df |> mutate("{col_edad}" := suppressWarnings(as.numeric(.data[[col_edad]])))
}

write_out(df, "04_datos_limpios_convertidos.csv")


cols_relevantes <- c(col_idempleado, col_nombre, col_puesto, col_departamento, col_edad, col_salario, col_fecha, col_horasextras, col_estatus)
cols_relevantes <- cols_relevantes[!is.na(cols_relevantes)]
df_red <- df |> select(any_of(cols_relevantes))


if (!is.na(col_estatus)) df_red <- df_red |> filter(.data[[col_estatus]] == "Activo")


df_reducida <- df_red |> select(-any_of(col_nombre))
write_out(df_reducida, "05_tabla_reducida.csv")


if (!is.na(col_departamento) && !is.na(col_salario)) {
  salario_prom_depto <- df_reducida |>
    filter(!is.na(.data[[col_salario]]), !is.na(.data[[col_departamento]])) |>
    group_by(.data[[col_departamento]]) |>
    summarise(salario_promedio = mean(.data[[col_salario]], na.rm = TRUE), .groups = "drop") |>
    arrange(desc(salario_promedio))

  write_out(salario_prom_depto, "06_salario_promedio_por_departamento.csv")

  p_bar <- salario_prom_depto |>
    ggplot(aes(x = reorder(.data[[col_departamento]], salario_promedio), y = salario_promedio)) +
    geom_col() +
    coord_flip() +
    labs(title = "Salario promedio por Departamento", x = "Departamento", y = "Salario promedio") +
    theme_minimal()
  save_plot(p_bar, "06_salario_promedio_por_departamento.jpg", w = 8, h = 5, dpi = 150)
}


df_bins <- df_reducida


if (!is.na(col_edad)) {
  df_bins <- df_bins |>
    mutate(edad_bin = case_when(
      !is.na(.data[[col_edad]]) & .data[[col_edad]] >= 18 & .data[[col_edad]] <= 30 ~ "Joven",
      !is.na(.data[[col_edad]]) & .data[[col_edad]] >= 31 & .data[[col_edad]] <= 45 ~ "Adulto",
      !is.na(.data[[col_edad]]) & .data[[col_edad]] >= 46 ~ "Senior",
      TRUE ~ NA_character_
    )) |>
    mutate(edad_bin = factor(edad_bin, levels = c("Joven", "Adulto", "Senior")))
}


if (!is.na(col_salario)) {
  qs <- quantile(df_bins[[col_salario]], probs = c(0, 1/3, 2/3, 1), na.rm = TRUE, names = FALSE)
  qs[2] <- max(qs[2], qs[1] + .Machine$double.eps)
  qs[3] <- max(qs[3], qs[2] + .Machine$double.eps)

  df_bins <- df_bins |>
    mutate(salario_bin = cut(.data[[col_salario]],
                             breaks = qs,
                             include.lowest = TRUE,
                             labels = c("Bajo", "Medio", "Alto")))
}


conteo_salario_bins <- df_bins |>
  count(salario_bin, name = "n") |>
  arrange(desc(n))
write_out(conteo_salario_bins, "07_conteo_empleados_por_bin_salario.csv")

p_bins <- conteo_salario_bins |>
  ggplot(aes(x = salario_bin, y = n)) +
  geom_col() +
  labs(title = "Conteo de empleados por bin de salario", x = "Bin salario", y = "Conteo") +
  theme_minimal()
save_plot(p_bins, "07_conteo_empleados_por_bin_salario.jpg", w = 6, h = 4, dpi = 150)


df_norm <- df_bins
if (!is.na(col_salario)) df_norm <- df_norm |> mutate(salario_norm = minmax(.data[[col_salario]]))
if (!is.na(col_edad))    df_norm <- df_norm |> mutate(edad_norm    = minmax(.data[[col_edad]]))

comparacion <- df_norm |>
  select(any_of(c(col_idempleado, col_departamento, col_salario, "salario_norm", col_edad, "edad_norm"))) |>
  head(20)
write_out(comparacion, "08_comparacion_original_vs_normalizado.csv")


set.seed(42)


if (nrow(df_norm) >= 2) {
  idx_half <- sample(seq_len(nrow(df_norm)), size = floor(0.5 * nrow(df_norm)))
  muestra_50 <- df_norm[idx_half, , drop = FALSE]
  write_out(muestra_50, "09_muestra_aleatoria_50_por_ciento.csv")
}


if (!is.na(col_departamento) && nrow(df_norm) >= 2) {
  estrat <- df_norm |>
    group_by(.data[[col_departamento]]) |>
    group_modify(~ .x[sample(seq_len(nrow(.x)), size = max(1, floor(0.5*nrow(.x)))), , drop = FALSE]) |>
    ungroup()
  write_out(estrat, "10_muestreo_estratificado_departamento_50.csv")
}


ventajas_estratificado <- tribble(
  ~Aspecto, ~Ventaja,
  "Representatividad", "Garantiza que cada Departamento esté representado según su peso, evitando sesgos de sub/ sobre-muestreo.",
  "Precisión", "Reduce la varianza de las estimaciones dentro de cada estrato si son más homogéneos internamente.",
  "Comparabilidad", "Facilita comparaciones entre estratos con tamaños controlados.",
  "Eficiencia", "Para un mismo tamaño de muestra total, puede lograr menor error que el muestreo aleatorio simple."
)
write_out(ventajas_estratificado, "11_ventajas_muestreo_estratificado.csv")


cols_pca <- c(col_edad, col_salario, col_horasextras)
cols_pca <- cols_pca[!is.na(cols_pca)]
df_pca <- df_norm |> select(any_of(c(cols_pca, col_departamento)))


for (cc in cols_pca) df_pca[[cc]] <- suppressWarnings(as.numeric(df_pca[[cc]]))


df_pca_num <- df_pca |> drop_na(any_of(cols_pca))

if (nrow(df_pca_num) >= 2 && length(cols_pca) >= 2) {
  m <- scale(df_pca_num |> select(all_of(cols_pca)))
  pca_fit <- prcomp(m, center = FALSE, scale. = FALSE)

  var_exp <- (pca_fit$sdev^2) / sum(pca_fit$sdev^2)
  var_exp_tbl <- tibble(PC = paste0("PC", seq_along(var_exp)),
                        VarianzaExplicada = var_exp,
                        VarianzaAcum = cumsum(var_exp))
  write_out(var_exp_tbl, "12_pca_varianza_explicada.csv")

  scores <- as_tibble(pca_fit$x[, 1:2, drop = FALSE]) |>
    mutate(Departamento = if (!is.na(col_departamento)) df_pca_num[[col_departamento]] else NA_character_)
  write_out(scores, "13_pca_scores_2d.csv")

  loadings <- as_tibble(pca_fit$rotation[, 1:2, drop = FALSE], rownames = "Variable")
  write_out(loadings, "14_pca_cargas_2d.csv")

  p_scatter <- scores |>
    ggplot(aes(x = PC1, y = PC2, label = NULL, shape = !is.na(Departamento))) +
    { if (!is.na(col_departamento)) geom_point(aes(color = Departamento)) else geom_point() } +
    labs(title = "PCA (2 componentes)",
         subtitle = paste("Var. Exp. PC1:", percent(var_exp[1]), "| PC2:", percent(var_exp[2])),
         x = "PC1", y = "PC2") +
    theme_minimal()
  save_plot(p_scatter, "15_pca_scatter.jpg", w = 7, h = 5, dpi = 150)

  pc1 <- loadings |>
    select(Variable, PC1) |>
    arrange(desc(abs(PC1)))
  write_out(pc1, "16_interpretacion_pc1_por_cargas.csv")
}


write_out(df_norm, "17_dataset_transformado_completo.csv")

message(sprintf("Listo. Revisa la carpeta '%s' para tablas y gráficos.", OUT_DIR))
