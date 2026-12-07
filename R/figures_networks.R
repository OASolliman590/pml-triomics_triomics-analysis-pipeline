if (getRversion() >= "2.15.1") utils::globalVariables(".data")

triomics_lipid_network_data <- function(lipid_mappings) {
  records <- list()
  if (!is.list(lipid_mappings) || is.data.frame(lipid_mappings)) {
    return(list(status = "unavailable", reason_code = "D_LIPID_NETWORK_INPUT_UNAVAILABLE",
                nodes = data.frame(), edges = data.frame()))
  }
  for (resource_id in names(lipid_mappings) %||% character()) {
    mapping <- lipid_mappings[[resource_id]]
    observations <- if (is.list(mapping)) mapping$observations else NULL
    if (!is.list(observations) || is.data.frame(observations)) next
    for (observation in observations) {
      if (!is.list(observation) || !identical(as.character(observation$mapping_status %||% ""), "mapped")) next
      class <- as.character(observation$class %||% "")
      carbons <- suppressWarnings(as.integer(as.character(observation$carbons %||% NA_character_)))
      unsaturations <- suppressWarnings(as.integer(as.character(observation$unsaturations %||% NA_character_)))
      valid <- length(class) == 1L && !is.na(class) &&
        grepl("^[A-Za-z][A-Za-z0-9_-]{0,31}$", class) &&
        length(carbons) == 1L && !is.na(carbons) && carbons >= 2L &&
        length(unsaturations) == 1L && !is.na(unsaturations) &&
        unsaturations >= 0L && unsaturations < carbons
      if (!valid) next
      records[[length(records) + 1L]] <- list(
        class = class, carbons = carbons, unsaturations = unsaturations
      )
    }
  }
  if (!length(records)) {
    return(list(status = "unavailable", reason_code = "D_LIPID_NETWORK_NO_QUALIFIED_COMPOSITIONS",
                nodes = data.frame(), edges = data.frame()))
  }
  nodes <- unique(data.frame(
    class = vapply(records, `[[`, character(1L), "class"),
    carbons = vapply(records, `[[`, integer(1L), "carbons"),
    unsaturations = vapply(records, `[[`, integer(1L), "unsaturations"),
    stringsAsFactors = FALSE
  ))
  nodes <- nodes[order(nodes$class, nodes$carbons, nodes$unsaturations, method = "radix"), , drop = FALSE]
  nodes$id <- paste(nodes$class, nodes$carbons, nodes$unsaturations, sep = "|")
  nodes$label <- paste0(nodes$class, " ", nodes$carbons, ":", nodes$unsaturations)
  edges <- triomics_lipid_network_edges(nodes)
  list(
    status = if (nrow(edges)) "available" else "unavailable",
    reason_code = if (nrow(edges)) NULL else "D_LIPID_NETWORK_NO_COMPOSITION_ADJACENCY",
    nodes = nodes, edges = edges
  )
}

triomics_lipid_network_edges <- function(nodes) {
  empty <- data.frame(from = character(), to = character(), transition = character(),
                      label = character(), stringsAsFactors = FALSE)
  if (!is.data.frame(nodes) || nrow(nodes) < 2L) return(empty)
  rows <- list()
  for (i in seq_len(nrow(nodes))) {
    candidates <- which(nodes$class == nodes$class[[i]] & seq_len(nrow(nodes)) != i)
    for (j in candidates) {
      transition <- if (nodes$carbons[[j]] == nodes$carbons[[i]] + 2L &&
                        nodes$unsaturations[[j]] == nodes$unsaturations[[i]]) {
        "potential_elongation"
      } else if (nodes$carbons[[j]] == nodes$carbons[[i]] &&
                 nodes$unsaturations[[j]] == nodes$unsaturations[[i]] + 1L) {
        "potential_desaturation"
      } else {
        NULL
      }
      if (is.null(transition)) next
      rows[[length(rows) + 1L]] <- data.frame(
        from = nodes$id[[i]], to = nodes$id[[j]], transition = transition,
        label = if (identical(transition, "potential_elongation")) "potential +2 C" else "potential +1 double bond",
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

triomics_network_empty_panel <- function(title, reason) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0,
                      label = paste0("Panel unavailable\n", reason), colour = "#59636e", size = 3.5) +
    ggplot2::xlim(-1, 1) + ggplot2::ylim(-1, 1) +
    ggplot2::theme_void() + ggplot2::labs(title = title)
}

triomics_ppi_panel_data <- function(ppi) {
  empty_edges <- data.frame(from = character(), to = character(), score = numeric(),
                            stringsAsFactors = FALSE)
  ppi_status <- if (is.list(ppi)) as.character(ppi$status %||% "") else ""
  has_edge_list <- is.list(ppi) && is.list(ppi$edges) && length(ppi$edges) > 0L
  if (!ppi_status %in% c("available", "partial") || !has_edge_list) {
    reason <- if (is.list(ppi) && triomics_d_nonempty_string(ppi$reason_code %||% NULL)) {
      as.character(ppi$reason_code)
    } else if (identical(ppi_status, "available")) {
      "D_STRING_NO_INTERACTIONS"
    } else {
      "D_STRING_API_UNREACHABLE"
    }
    return(list(status = "unavailable", reason_code = reason,
                network_version = as.character(ppi$network_version %||% "not_reported"),
                nodes = data.frame(), edges = empty_edges))
  }
  valid <- Filter(function(edge) {
    is.list(edge) && triomics_d_nonempty_string(edge$from) && triomics_d_nonempty_string(edge$to) &&
      triomics_d_nonempty_string(edge$taxon_id) && is.numeric(edge$score) && length(edge$score) == 1L &&
      is.finite(edge$score) && edge$score >= 0.7 && edge$score <= 1
  }, ppi$edges)
  if (!length(valid)) {
    return(list(status = "unavailable", reason_code = "D_STRING_EDGES_INVALID",
                network_version = as.character(ppi$network_version %||% "not_reported"),
                nodes = data.frame(), edges = empty_edges))
  }
  edges <- do.call(rbind, lapply(valid, function(edge) data.frame(
    from = as.character(edge$from), to = as.character(edge$to), score = as.numeric(edge$score),
    stringsAsFactors = FALSE
  )))
  node_rows <- list()
  for (edge in valid) {
    node_rows[[as.character(edge$from)]] <- as.character(edge$label_from %||% edge$from)
    node_rows[[as.character(edge$to)]] <- as.character(edge$label_to %||% edge$to)
  }
  nodes <- data.frame(id = names(node_rows), label = unlist(node_rows, use.names = FALSE),
                      stringsAsFactors = FALSE)
  nodes <- nodes[order(nodes$id, method = "radix"), , drop = FALSE]
  edges <- unique(edges)
  list(status = ppi_status, reason_code = ppi$reason_code %||% NULL,
       network_version = as.character(ppi$network_version %||% "not_reported"),
       nodes = nodes, edges = edges)
}

triomics_ppi_plot <- function(panel) {
  pal <- triomics_figure_palette()
  if (!panel$status %in% c("available", "partial")) {
    return(triomics_network_empty_panel("PPI network", panel$reason_code %||% "No qualified PPI edges."))
  }
  nodes <- panel$nodes
  edges <- panel$edges
  if (!nrow(nodes)) {
    return(triomics_network_empty_panel("PPI network", "No STRING interactions met the score threshold."))
  }
  graph <- igraph::graph_from_data_frame(
    edges[c("from", "to")], directed = FALSE,
    vertices = data.frame(name = nodes$id, label = nodes$label, stringsAsFactors = FALSE)
  )
  coordinates <- if (nrow(nodes) > 2L && nrow(edges)) {
    graphlayouts::layout_with_stress(graph)
  } else {
    igraph::layout_in_circle(graph)
  }
  nodes$x <- coordinates[, 1L]
  nodes$y <- coordinates[, 2L]
  nodes$degree <- as.numeric(igraph::degree(graph))[match(nodes$id, igraph::V(graph)$name)]
  edges$x <- nodes$x[match(edges$from, nodes$id)]
  edges$y <- nodes$y[match(edges$from, nodes$id)]
  edges$xend <- nodes$x[match(edges$to, nodes$id)]
  edges$yend <- nodes$y[match(edges$to, nodes$id)]
  ggplot2::ggplot(nodes, ggplot2::aes(x = .data$x, y = .data$y)) +
    ggplot2::geom_segment(
      data = edges,
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend, linewidth = .data$score),
      colour = "#94a3b8", alpha = 0.78, inherit.aes = FALSE
    ) +
    ggplot2::scale_linewidth_continuous(range = c(0.45, 2.0), name = "STRING score") +
    ggplot2::geom_point(ggplot2::aes(size = .data$degree), colour = pal[["navy"]], alpha = 0.92) +
    ggplot2::scale_size_continuous(range = c(3.0, 7.5), name = "Degree") +
    ggrepel::geom_label_repel(
      ggplot2::aes(label = .data$label), seed = 1, size = 2.8,
      fill = "white", alpha = 0.92, label.size = 0.2,
      box.padding = 0.35, max.overlaps = Inf
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.16)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.16)) +
    triomics_figure_theme() +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank()
    ) +
    ggplot2::labs(
      title = paste("STRING", panel$network_version, "protein associations"),
      subtitle = "Association score >= 0.7; not a direct-binding assay"
    )
}

triomics_lipid_plot <- function(panel) {
  pal <- triomics_figure_palette()
  if (!identical(panel$status, "available") || !nrow(panel$nodes) || !nrow(panel$edges)) {
    return(triomics_network_empty_panel("Lipid composition adjacency",
      panel$reason_code %||% "No adjacent compositions with a potential transition."))
  }
  nodes <- panel$nodes
  edges <- panel$edges
  edges$from_index <- match(edges$from, nodes$id)
  edges$to_index <- match(edges$to, nodes$id)
  edges$x <- nodes$carbons[edges$from_index]
  edges$y <- nodes$unsaturations[edges$from_index]
  edges$xend <- nodes$carbons[edges$to_index]
  edges$yend <- nodes$unsaturations[edges$to_index]
  edges$transition_label <- ifelse(edges$transition == "potential_elongation",
                                   "Elongation (+2 C)", "Desaturation (+1 DB)")
  nodes$label_x <- nodes$carbons
  nodes$label_y <- nodes$unsaturations
  ggplot2::ggplot() +
    ggplot2::geom_curve(
      data = edges,
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend, colour = .data$transition_label),
      curvature = 0.22, linewidth = 0.85,
      arrow = grid::arrow(length = grid::unit(0.11, "inches"), type = "closed"),
      alpha = 0.88
    ) +
    ggplot2::scale_colour_manual(values = c("Elongation (+2 C)" = pal[["navy"]],
                                            "Desaturation (+1 DB)" = pal[["vermilion"]])) +
    ggplot2::geom_point(data = nodes, ggplot2::aes(x = .data$carbons, y = .data$unsaturations),
                        size = 3.2, colour = pal[["teal"]]) +
    ggrepel::geom_label_repel(
      data = nodes, ggplot2::aes(x = .data$label_x, y = .data$label_y, label = .data$label),
      seed = 1, size = 2.8, fill = "white", alpha = 0.92, label.size = 0.2,
      box.padding = 0.35, max.overlaps = Inf
    ) +
    ggplot2::geom_text(
      data = edges,
      ggplot2::aes(x = (.data$x + .data$xend) / 2, y = (.data$y + .data$yend) / 2 + 0.14, label = .data$label),
      size = 2.4, colour = "#334155", inherit.aes = FALSE
    ) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(), expand = ggplot2::expansion(mult = 0.14)) +
    ggplot2::scale_y_continuous(breaks = scales::breaks_pretty(), expand = ggplot2::expansion(mult = 0.18)) +
    triomics_figure_theme() +
    ggplot2::labs(
      title = "Lipid composition adjacency and potential transitions",
      subtitle = "Curved arrows trace observed +2 carbon and +1 double-bond steps within lipid classes",
      x = "Total carbon count", y = "Total double-bond count", colour = NULL
    )
}

triomics_render_figure_networks <- function(ppi, lipid_mappings, figures_dir) {
  needed <- c("ggplot2", "igraph", "graphlayouts", "patchwork", "ggrepel")
  if (!all(vapply(needed, requireNamespace, logical(1L), quietly = TRUE))) {
    return(list(status = "unavailable", reason = "Missing ggplot2/igraph/graphlayouts/patchwork/ggrepel.",
                panels = list(ppi = list(status = "unavailable", reason_code = "D_FIGURE_PACKAGE_MISSING"),
                              lipid = list(status = "unavailable", reason_code = "D_FIGURE_PACKAGE_MISSING"))))
  }
  ppi_panel <- triomics_ppi_panel_data(ppi)
  lipid_panel <- triomics_lipid_network_data(lipid_mappings)
  status <- if (ppi_panel$status %in% c("available", "partial") || identical(lipid_panel$status, "available")) {
    "available"
  } else {
    "unavailable"
  }
  panel_records <- list(
    ppi = list(status = ppi_panel$status, reason_code = ppi_panel$reason_code,
               edge_count = as.integer(nrow(ppi_panel$edges))),
    lipid = list(status = lipid_panel$status, reason_code = lipid_panel$reason_code,
                 node_count = as.integer(nrow(lipid_panel$nodes)),
                 edge_count = as.integer(nrow(lipid_panel$edges)))
  )
  if (identical(status, "unavailable")) {
    return(list(status = status,
                reason = "No PPI or observed lipid-composition adjacency panel was available.",
                panels = panel_records, lipid_edges = list()))
  }
  ppi_plot <- triomics_ppi_plot(ppi_panel)
  lipid_plot <- triomics_lipid_plot(lipid_panel)
  plot <- patchwork::wrap_plots(ppi_plot, lipid_plot, ncol = 2L) +
    patchwork::plot_annotation(tag_levels = "A")
  pdf <- file.path(figures_dir, "fig6-networks.pdf")
  png <- file.path(figures_dir, "fig6-networks.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13, height = 5.4)
  result <- list(
    status = status,
    panels = panel_records,
    lipid_edges = lapply(seq_len(nrow(lipid_panel$edges)), function(i) as.list(lipid_panel$edges[i, , drop = FALSE]))
  )
  if (identical(status, "unavailable")) return(result)
  result$html <- triomics_figure_html_block(
    "figure-6", "Figure 6. Protein associations and lipid composition adjacency",
    "Public STRING association scores of 0.7 or higher and adjacent compositions present in mapped lipid records; STRING scores do not establish direct binding.",
    png, "figures/fig6-networks.pdf"
  )
  result
}
