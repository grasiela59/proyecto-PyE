#Normalización de nombres de provincias
normalizar_pcia <- function(texto) {
  texto %>%
    stringi::stri_trans_general("Latin-ASCII") %>%
    toupper() %>%
    str_replace_all("[[:punct:]]", " ") %>%
    str_squish()
}
