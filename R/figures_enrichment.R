if (getRversion() >= "2.15.1") utils::globalVariables(".data")

triomics_network_plot <- function(nodes, edges, title) {
  pal <- triomics_figure_palette()
  if (!nrow(nodes)) return(ggplot2::ggplot() + ggplot2::theme_void() + ggplot2::labs(title = title))
  graph <- igraph::graph_from_data_frame(edges, directed = FALSE, vertices = nodes$id)
  xy <- if (nrow(nodes) > 2L && nrow(edges)) {
    graphlayouts::layout_with_stress(graph)
  } else {
    igraph::layout_in_circle(graph)
  }
  nodes$x <- xy[, 1L]
  nodes$y <- xy[, 2L]
  if (!"size" %in% names(nodes)) nodes$size <- rep(4, nrow(nodes))
  from <- match(edges$from, nodes$id)
  to <- match(edges$to, nodes$id)
  edges$x <- nodes$x[from]
  edges$y <- nodes$y[from]
  edges$xend <- nodes$x[to]
  edges$yend <- nodes$y[to]
  if (!"jaccard" %in% names(edges)) edges$jaccard <- rep(0.5, nrow(edges))
  p <- ggplot2::ggplot(nodes, ggplot2::aes(x = .data$x, y = .data$y))
  if (nrow(edges)) {
    p <- p + ggplot2::geom_segment(
      data = edges,
      ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend, yend = .data$yend, linewidth = .data$jaccard),
      colour = "#94a3b8", alpha = 0.75, inherit.aes = FALSE
    ) +
      ggplot2::scale_linewidth_continuous(range = c(0.4, 2.0), name = "Jaccard")
  }
  p +
    ggplot2::geom_point(ggplot2::aes(size = .data$size), colour = pal[["navy"]], alpha = 0.9) +
    ggplot2::scale_size_continuous(range = c(3, 7), name = "Measured set size") +
    ggrepel::geom_label_repel(
      ggplot2::aes(label = .data$label), seed = 1, size = 2.8,
      fill = "white", alpha = 0.92, label.size = 0.2,
      box.padding = 0.35, max.overlaps = Inf
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.18)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.18)) +
    triomics_figure_theme() +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_blank()
    ) +
    ggplot2::labs(title = title, subtitle = "Edges connect gene/pathway sets with Jaccard overlap >= 0.25")
}

triomics_enrichment_edges <- function(members) {
  edges <- data.frame(from = character(), to = character(), stringsAsFactors = FALSE)
  if (length(members) < 2L) return(edges)
  pairs <- utils::combn(seq_along(members), 2L)
  keep <- apply(pairs, 2L, function(i) {
    a <- members[[i[1L]]]
    b <- members[[i[2L]]]
    n <- length(union(a, b))
    n > 0L && length(intersect(a, b)) / n >= 0.25
  })
  if (!any(keep)) return(edges)
  data.frame(from = names(members)[pairs[1L, keep]], to = names(members)[pairs[2L, keep]],
             stringsAsFactors = FALSE)
}

triomics_render_figure_enrichment <- function(claims, figures_dir) {
  pal <- triomics_figure_palette()
  method_colors <- c(
    "ORA up" = pal[["up"]],
    "ORA down" = pal[["down"]],
    "ORA unsigned" = pal[["slate"]],
    "cameraPR Up" = pal[["amber"]],
    "cameraPR Down" = pal[["navy"]]
  )
  plots <- list()
  for (claim in claims) {
    if (!identical(claim$status, "complete")) next
    result <- claim$set_family$result
    methods <- list(unsigned = result$sets, up = result$directional$up$sets,
                    down = result$directional$down$sets, cameraPR = result$cameraPR$sets)
    rows <- list()
    for (method in names(methods)) {
      for (set in methods[[method]]) {
        if (!is.numeric(set$q) || !is.finite(set$q)) next
        label <- triomics_figure_clean_label(triomics_report_identifier(set, "set_id"), max_chars = 36L)
        rows[[length(rows) + 1L]] <- data.frame(
          set = label,
          method = if (method == "cameraPR") paste("cameraPR", set$direction) else paste("ORA", method),
          value = -log10(max(set$q, .Machine$double.xmin)),
          stringsAsFactors = FALSE
        )
      }
    }
    if (!length(rows)) next
    bars <- do.call(rbind, rows)
    top_sets <- names(sort(tapply(bars$value, bars$set, max), decreasing = TRUE))
    bars <- bars[bars$set %in% utils::head(top_sets, 15L), , drop = FALSE]
    bars$set <- factor(bars$set, levels = rev(utils::head(top_sets, 15L)))

    declared <- Filter(function(s) isTRUE(s$eligible), claim$set_family$declared)
    members <- lapply(declared, function(s) intersect(unlist(s$members), unlist(claim$measured_universe$ids)))
    names(members) <- vapply(declared, triomics_report_identifier, character(1), key = "set_id")
    members <- members[lengths(members) > 0L]
    nodes <- data.frame(
      id = names(members),
      label = triomics_figure_clean_label(names(members), max_chars = 28L),
      size = as.numeric(lengths(members)),
      stringsAsFactors = FALSE
    )

    present_methods <- unique(bars$method)
    fill_vals <- method_colors[present_methods]
    missing_cols <- is.na(fill_vals)
    if (any(missing_cols)) {
      fallback_pal <- unname(c(pal[["teal"]], pal[["plum"]], pal[["sky"]], pal[["vermilion"]]))
      fill_vals[missing_cols] <- rep(fallback_pal, length.out = sum(missing_cols))
      names(fill_vals) <- present_methods
    }

    a <- ggplot2::ggplot(bars, ggplot2::aes(x = .data$value, y = .data$set, fill = .data$method)) +
      ggplot2::geom_vline(xintercept = -log10(0.05), linetype = "dashed", color = "#64748b", linewidth = 0.45) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.78), width = 0.7, alpha = 0.9) +
      ggplot2::scale_fill_manual(values = fill_vals) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.1))) +
      triomics_figure_theme() +
      ggplot2::labs(
        x = expression(-log[10] ~ "(BH-adjusted q)"), y = NULL, fill = NULL,
        title = paste("Directional enrichment:", triomics_figure_clean_label(triomics_report_identifier(claim$identity, "claim_id"))),
        subtitle = "Dashed line marks q = 0.05"
      )
    enr_edges <- triomics_enrichment_edges(members)
    if (nrow(enr_edges)) {
      enr_edges$jaccard <- vapply(seq_len(nrow(enr_edges)), function(k) {
        a <- members[[enr_edges$from[[k]]]]
        b <- members[[enr_edges$to[[k]]]]
        u <- length(union(a, b))
        if (u > 0L) length(intersect(a, b)) / u else 0
      }, numeric(1L))
    }
    b <- triomics_network_plot(nodes, enr_edges, "Pathway overlap network (EnrichmentMap)")
    plots <- c(plots, list(a, b))
  }
  if (!length(plots)) return(list(status = "unavailable", reason = "No qualified enrichment results."))
  plot <- patchwork::wrap_plots(plots, ncol = 2L) +
    patchwork::plot_annotation(
      title = "Figure 5. Directional Pathway Enrichment and Measured-Set Overlap",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )
  pdf <- file.path(figures_dir, "fig5-enrichment.pdf")
  png <- file.path(figures_dir, "fig5-enrichment.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13.5, height = max(5.4, 3.4 * (length(plots) / 2)))
  list(status = "available", html = triomics_figure_html_block("figure-5", "Figure 5. Enrichment",
       "BH-adjusted directional ORA and cameraPR set tests alongside measured-entity Jaccard overlap (>= 0.25).", png, "figures/fig5-enrichment.pdf"))
}
