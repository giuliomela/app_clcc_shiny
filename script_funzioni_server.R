# Script per la creazione del grafico della dashboard


# Funzione per calcolare il colore del testo in base alla luminosità dello sfondo
get_text_color <- function(hex_color) {
  rgb_vals <- hex2RGB(hex_color)@coords  # Converte HEX in valori RGB
  luminance <- sum(rgb_vals * c(0.299, 0.587, 0.114))  # Formula per la luminosità percepita
  ifelse(luminance > 0.5, "black", "white")  # Testo nero su sfondi chiari, bianco su sfondi scuri
}


# Grafico stacked per veicolo

plot_stacked_vehicle <- function(data, cat, palette_type) {
  # Creazione della palette all'interno della funzione
  fase_vals <- sort(unique(data$fase))
  fase_pal <- viridis::viridis(length(fase_vals), option = palette_type) %>% setNames(fase_vals)

  base_dati <- data %>%
    filter(categoria == cat) %>%
    group_by(veicolo) %>%
    mutate(fase = fct_reorder(fase, valore)) %>%
    ungroup() %>%
    mutate(veicolo = fct_reorder(veicolo, valore, .fun = "sum"))

  if (nrow(base_dati) == 0) return(NULL)

  um <- unique(base_dati$um)
  mean_val <- mean(abs(base_dati$valore))
  exponent <- ifelse(mean_val == 0, 0, floor(log10(mean_val)))
  scale_factor <- 10^exponent
  scale_label <- ifelse(mean_val == 0, "", paste0(" (", um, " × 10^", exponent, ")"))

  base_dati <- base_dati %>%
    mutate(valore_scaled = valore / scale_factor, labs = round(valore_scaled, 3))

  plot <- ggplot(base_dati, aes(x = valore_scaled, y = veicolo, fill = fase, text = labs)) +
    geom_bar(stat = "identity", position = "stack") +
    scale_fill_manual(values = fase_pal) +
    theme_minimal() +
    theme(legend.position = "bottom") +
    labs(x = paste0(um, scale_label), y = "")

  ggplotly(plot, tooltip = "text")
}


plot_treemap <- function(data, cat, vei, palette_type) {
  # Creazione della palette all'interno della funzione
  fase_vals <- sort(unique(data$fase))
  fase_pal <- viridis::viridis(length(fase_vals), option = palette_type) %>% setNames(fase_vals)

  base_dati <- data %>%
    filter(categoria == cat, veicolo == vei) %>%
    mutate(fase = fct_reorder(fase, valore),
           label_share = str_wrap(
             paste0(fase, " ", round(valore / sum(valore) * 100), "%"),
             15)
    )

  if (nrow(base_dati) == 0) return(NULL)

  # Creiamo una mappa di colori per il testo
  fase_text_pal <- sapply(fase_pal, get_text_color)

  plot <- base_dati %>%
    ggplot(aes(area = valore, fill = fase, label = label_share)) +
    geom_treemap() +
    scale_fill_manual(values = fase_pal) +
    geom_treemap_text(aes(color = fase), reflow = TRUE, grow = TRUE) +
    scale_color_manual(values = fase_text_pal) +
    theme(legend.position = "none") +
    labs(x = "", fill = "", y = "")

  return(plot)
}


barplot_comparison <- function(data, cat, fas) {
  # Creazione della palette all'interno della funzione
  categoria_pal <- viridis::viridis(length(unique(data$categoria)), option = "turbo")
  categoria_pal <- setNames(categoria_pal, sort(unique(data$categoria)))

  base_dati <- data %>%
    filter(categoria == cat, fase == fas) %>%
    mutate(veicolo = fct_reorder(veicolo, valore),
           labs = round(valore, 1))

  if (nrow(base_dati) == 0) return(NULL)

  um <- unique(base_dati$um)
  mean_val <- mean(abs(base_dati$valore))
  exponent <- ifelse(mean_val == 0, 0, floor(log10(mean_val)))
  scale_factor <- 10^exponent
  scale_label <- ifelse(mean_val == 0, "", paste0(" (", um, " × 10^", exponent, ")"))

  base_dati <- base_dati %>%
    mutate(valore_scaled = valore / scale_factor, labs = round(valore_scaled, 1))

  comparison_plot <- base_dati %>%
    ggplot(aes(y = veicolo, x = valore_scaled, label = labs, text = labs)) +
    geom_bar(stat = "identity", fill = categoria_pal[cat]) +
    theme_minimal() +
    theme(legend.position = "none") +
    labs(x = paste0(um, scale_label), y = "")

  return(ggplotly(comparison_plot, tooltip = "text"))
}


barplot_comparison_wrap <- function(data, cat) {
  # Creazione della palette all'interno della funzione
  categoria_pal <- viridis::viridis(length(unique(data$categoria)), option = "turbo")
  categoria_pal <- setNames(categoria_pal, sort(unique(data$categoria)))

  base_dati <- data %>%
    filter(categoria == cat)

  if (nrow(base_dati) == 0) return(NULL)

  um <- unique(base_dati$um)
  mean_val <- mean(abs(base_dati$valore))
  exponent <- ifelse(mean_val == 0, 0, floor(log10(mean_val)))
  scale_factor <- 10^exponent
  scale_label <- ifelse(mean_val == 0, "", paste0(" (", um, " × 10^", exponent, ")"))

  base_dati <- base_dati %>%
    mutate(valore_scaled = valore / scale_factor,
           labs = round(valore_scaled, 3)) %>%
    mutate(veicolo = fct_reorder(veicolo, valore_scaled))

  plot <- base_dati %>%
    ggplot(aes(y = veicolo, x = valore_scaled, text = labs)) +
    geom_bar(stat = "identity", fill = categoria_pal[cat]) +
    theme_minimal() +
    theme(legend.position = "none") +
    labs(x = paste0(um, scale_label), y = "")

  return(ggplotly(plot, tooltip = "text"))
}

