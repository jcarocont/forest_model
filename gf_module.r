# ==========================================
# GRADIENT FOREST CASERO DESDE RANGER
# ==========================================

# 1. Extraer splits (variable → valores donde corta)
get_splits <- function(model) {
  split_varIDs <- unlist(model$forest$split.varIDs)
  split_values <- unlist(model$forest$split.values)
  data.frame(varID = split_varIDs, value = split_values)
}

# 2. Convertir varID → nombre humano
decode_varnames <- function(df, model) {
  vars <- model$forest$independent.variable.names
  df$var <- vars[df$varID + 1]
  df
}

# 3. Extraer todos los splits desde TODOS los modelos
collect_all_splits <- function(models) {
  out <- lapply(models, function(m) {
    df <- get_splits(m)
    decode_varnames(df, m)
  })
  do.call(rbind, out)
}

# 4. Construir curva acumulativa estilo GF
build_gf_curve <- function(split_df, var) {
  v <- sort(split_df$value[split_df$var == var])
  if(length(v) == 0) return(NULL)
  data.frame(
    var = var,
    value = v,
    cum = seq_along(v) / length(v)
  )
}

# 5. Curvas GF para TODAS las variables
build_all_curves <- function(split_df) {
  vars <- unique(split_df$var)
  curves <- lapply(vars, function(v) build_gf_curve(split_df, v))
  names(curves) <- vars
  curves
}

# 6. Transformar UNA variable ambiental contra UNA curva GF
transform_one <- function(env_vec, gf_curve) {
  approx(gf_curve$value, gf_curve$cum, xout = env_vec,
         ties = mean, rule = 2)$y
}

# 7. Transformar TODO el dataframe ambiental
transform_environment <- function(env_df, gf_curves) {
  env_trans <- env_df
  for(v in names(gf_curves)) {
    newname <- paste0(v, "_gf")
    env_trans[[newname]] <- transform_one(env_df[[v]], gf_curves[[v]])
  }
  env_trans
}

