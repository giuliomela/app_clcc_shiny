# Script per la creazione del grafico della dashboard


# Funzione per calcolare il colore del testo in base alla luminosità dello sfondo
get_text_color <- function(hex_color) {
  rgb_vals <- hex2RGB(hex_color)@coords  # Converte HEX in valori RGB
  luminance <- sum(rgb_vals * c(0.299, 0.587, 0.114))  # Formula per la luminosità percepita
  ifelse(luminance > 0.5, "black", "white")  # Testo nero su sfondi chiari, bianco su sfondi scuri
}

# Funzione scala



get_scaling <- function(um, scala, mean_val) {

    if (is.null(scala) || scala == "") {
    #warning("Scala non definita o vuota, ritorno scaling di default")
    return(list(fattore = 1, etichetta = um))
  }

  if (scala == "originale") {
    return(list(fattore = 1, etichetta = um))
  }

  if (is.null(um) || length(um) == 0) {
    warning("Unità di misura assente o non definita")
    return(list(fattore = 1, etichetta = ""))
  }

  if (scala == "auto") {
    exponent <- ifelse(mean_val == 0, 0, floor(log10(mean_val)))
    return(list(fattore = 10^(exponent), etichetta = paste0(um, " × 10^", exponent)))
  }

  # kg variants
  if (grepl("kg", um)) {
    scale_map <- c("t" = 1e3, "kg" = 1, "g" = 1e-3, "mg" = 1e-6, "ug" = 1e-9, "ng" = 1e-12)
    return(list(fattore = scale_map[[scala]], etichetta = scala))
  }

  # m3 variants
  if (grepl("m3", um)) {
    scale_map <- c("m3" = 1, "dm3" = 1e-3, "cm3" = 1e-6, "mm3" = 1e-9)
    return(list(fattore = scale_map[[scala]], etichetta = scala))
  }

  # MJ variants
  if (grepl("MJ", um)) {
    scale_map <- c("TJ" = 1e3, "MJ" = 1, "kJ" = 1e-3, "J" = 1e-6, "mJ" = 1e-9)
    return(list(fattore = scale_map[[scala]], etichetta = scala))
  }

  return(list(fattore = 1, etichetta = um))
}


# Grafico stacked per veicolo

plot_stacked_vehicle <- function(data = tables_tidy$passeggeri, cat = "Acidification",
                                 palette_type = "mako", scala = "auto", total = FALSE, metodo = "EF") {

  # Palette dinamica
  fase_vals <- sort(unique(data$fase))
  fase_pal <- viridis::viridis(length(fase_vals), option = palette_type) %>% setNames(fase_vals)

  base_dati <- data %>% filter(categoria == cat, metodo == {{metodo}})
  if (nrow(base_dati) == 0) return(NULL)


  um <- unique(base_dati$um)
  if (length(um) == 0) return(NULL)

  mean_val <- mean(abs(base_dati$valore))  # Calcolato SOLO su dati filtrati

  scala_usata <- get_scaling(um, scala, mean_val)

  base_dati <- base_dati %>%
    mutate(
      valore_scaled = valore / scala_usata$fattore,
      labs = paste0(fase, ": ", round(valore_scaled, 2), " ", scala_usata$etichetta),
      veicolo = fct_reorder(veicolo, valore, .fun = "sum")
    )

  if (isTRUE(total)) {

    base_dati <-
      base_dati |>
      group_by(veicolo) |>
      summarise(valore_scaled = sum(valore_scaled), .groups = "drop") |>
      mutate(labs = paste0(round(valore_scaled, 2), " ", scala_usata$etichetta))

    plot <- ggplot(base_dati, aes(x = valore_scaled, y = veicolo, text = labs)) +
      geom_bar(stat = "identity", position = "stack", fill = "tomato") +
      theme_minimal() +
      theme(legend.position = "none") +
      labs(x = scala_usata$etichetta, y = "")

  } else if (isFALSE(total)) {

    plot <- ggplot(base_dati, aes(x = valore_scaled, y = veicolo, fill = fase, text = labs)) +
      geom_bar(stat = "identity", position = "stack") +
      scale_fill_manual(values = fase_pal) +
      theme_minimal() +
      theme(legend.position = "bottom") +
      labs(x = scala_usata$etichetta, y = "")

  }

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


barplot_comparison <- function(data, cat, fas, scala, palette_type) {
  # Creazione della palette all'interno della funzione
  fase_vals <- sort(unique(data$fase))
  fase_pal <- viridis::viridis(length(fase_vals), option = palette_type) %>% setNames(fase_vals)

  base_dati <- data %>% filter(categoria == cat)
  if (nrow(base_dati) == 0) return(NULL)

  um <- unique(base_dati$um)
  if (length(um) == 0) return(NULL)

  mean_val <- mean(abs(base_dati$valore))  # Calcolato SOLO su dati filtrati

  scala_usata <- get_scaling(um, scala, mean_val)

  base_dati <- base_dati %>%
    mutate(
      valore_scaled = valore / scala_usata$fattore,
      labs = paste0(fase, ": ", round(valore_scaled, 2), " ", scala_usata$etichetta),
      veicolo = fct_reorder(veicolo, valore, .fun = "sum")
    )

  base_dati <- data %>%
    filter(categoria == cat, fase == fas) %>%
    mutate(veicolo = fct_reorder(veicolo, valore),
           valore_scaled = valore / scala_usata$fattore,
           labs = paste0(round(valore_scaled, 2), " ", scala_usata$etichetta))

  if (nrow(base_dati) == 0) return(NULL)

  comparison_plot <- base_dati %>%
    ggplot(aes(y = veicolo, x = valore_scaled, fill = fase, label = labs, text = labs)) +
    geom_bar(stat = "identity") +
    scale_fill_manual(values = fase_pal) +
    theme_minimal() +
    theme(legend.position = "none") +
    labs(x = scala_usata$etichetta, y = "")

  return(ggplotly(comparison_plot, tooltip = "text"))
}

barplot_clcc <-
  function(data, clcc_nc, clcc_c, metodo = "CLCC"){

    filtering_cat <-
      case_when(
        isTRUE(clcc_nc) & isTRUE(clcc_c) ~ c("non-critical-CLCC", "critical-CLCC"),
        isTRUE(clcc_nc) & isFALSE(clcc_c) ~ c("non-critical-CLCC"),
        isFALSE(clcc_nc) & isTRUE(clcc_c) ~ c("critical-CLCC"),
        isFALSE(clcc_nc) & isFALSE(clcc_c) ~ ""
      )

      base_dati <- data %>%
        filter(categoria %in% filtering_cat, metodo == {{metodo}}) |>
        group_by(veicolo, categoria) |>
        summarise(valore = sum(valore), .groups = "drop") |>
        mutate(labs = round(valore, 5),
               veicolo = fct_reorder(veicolo, valore, .fun = "sum"))

      plot <-
        base_dati |>
        ggplot(aes(y = veicolo, x = valore, fill = categoria, label = labs, text = labs)) +
        geom_bar(stat = "identity", position = "stack") +
        scale_fill_manual(values = c("critical-CLCC" = "gold", "non-critical-CLCC" = "purple")) +
        theme_minimal() +
        theme(legend.position = "bottom") +
        labs(x = "Euro", y = "")

      return(ggplotly(plot, tooltip = "text"))


  }


# barplot_comparison_wrap <- function(data, cat) {
#   # Creazione della palette all'interno della funzione
#   categoria_pal <- viridis::viridis(length(unique(data$categoria)), option = "turbo")
#   categoria_pal <- setNames(categoria_pal, sort(unique(data$categoria)))
#
#   base_dati <- data %>%
#     filter(categoria == cat)
#
#   if (nrow(base_dati) == 0) return(NULL)
#
#   um <- unique(base_dati$um)
#   mean_val <- mean(abs(base_dati$valore))
#   exponent <- ifelse(mean_val == 0, 0, floor(log10(mean_val)))
#   scale_factor <- 10^exponent
#   scale_label <- ifelse(mean_val == 0, "", paste0(" (", um, " × 10^", exponent, ")"))
#
#   base_dati <- base_dati %>%
#     mutate(valore_scaled = valore / scale_factor,
#            labs = round(valore_scaled, 3)) %>%
#     mutate(veicolo = fct_reorder(veicolo, valore_scaled))
#
#   plot <- base_dati %>%
#     ggplot(aes(y = veicolo, x = valore_scaled, text = labs)) +
#     geom_bar(stat = "identity", fill = categoria_pal[cat]) +
#     theme_minimal() +
#     theme(legend.position = "none") +
#     labs(x = paste0(um, scale_label), y = "")
#
#   return(ggplotly(plot, tooltip = "text"))
# }
#
