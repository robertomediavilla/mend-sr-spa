
# Dichotomise and make numeric while keeping variables --------------------

make_dic <- function(data, var, fun) {
  
  original <- data[[var]]
  new_var  <- fun(original)
  
  # Convertir a numérica si es factor de caracteres 0/1
  if (is.factor(new_var)) new_var <- as.character(new_var)
  if (!is.numeric(new_var)) new_var <- as.numeric(new_var)
  
  # Copiar etiquetas si existen
  attrs <- attributes(original)
  if (!is.null(attrs$labels)) attr(new_var, "labels") <- attrs$labels
  if (!is.null(attrs$label))  attr(new_var, "label")  <- attrs$label
  
  return(new_var)
}
