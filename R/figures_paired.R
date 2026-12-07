if (getRversion() >= "2.15.1") utils::globalVariables(".data")

triomics_paired_extract_blocks <- function(data, config, loaded) {
  assays <- loaded$payloads$a$blocks %||% list()
  if (!is.list(assays) || !length(assays)) return(list())
  out <- list()
  for (block in assays) {
    if (!is.list(block)) next
    block_id <- as.character(block$block_id %||% "")
    feature_keys <- as.character(unlist(block$feature_keys %||% list(), use.names = FALSE))
    sample_ids <- as.character(unlist(block$sample_ids %||% list(), use.names = FALSE))
    mat <- triomics_figure_suite_matrix(
      list(rows = as.list(feature_keys), columns = as.list(sample_ids), values = block$values),
      allow_missing = TRUE
    )
    if (!nzchar(block_id) || is.null(mat)) next
    meta <- triomics_figure_suite_verified_metadata(config, loaded, sample_ids)
    if (!identical(meta$status, "verified")) next
    design <- meta$design
    is_paired <- identical(as.character(design$kind %||% ""), "paired")
    ref_lvl <- as.character(design$reference_level %||% meta$condition_levels[[1L]])
    tgt_lvl <- as.character(design$target_level %||% meta$condition_levels[[min(2L, length(meta$condition_levels))]])
    sm <- meta$sample_metadata
    sm$cond_chr <- as.character(sm$condition)

    ref_idx <- which(sm$cond_chr == ref_lvl)
    tgt_idx <- which(sm$cond_chr == tgt_lvl)
    pair_ref_cols <- integer()
    pair_tgt_cols <- integer()
    pair_subjects <- character()
    if (is_paired && !anyNA(sm$subject_id) && all(nzchar(sm$subject_id))) {
      subjs <- intersect(unique(sm$subject_id[ref_idx]), unique(sm$subject_id[tgt_idx]))
      for (sj in subjs) {
        r_i <- ref_idx[sm$subject_id[ref_idx] == sj]
        t_i <- tgt_idx[sm$subject_id[tgt_idx] == sj]
        if (length(r_i) == 1L && length(t_i) == 1L) {
          pair_ref_cols <- c(pair_ref_cols, r_i)
          pair_tgt_cols <- c(pair_tgt_cols, t_i)
          pair_subjects <- c(pair_subjects, sj)
        }
      }
    }
    lbl_map <- triomics_figure_feature_labels(feature_keys, loaded = loaded, max_chars = 28L)
    out[[block_id]] <- list(
      block_id = block_id,
      matrix = mat,
      feature_keys = feature_keys,
      labels = lbl_map,
      sample_metadata = sm,
      is_paired = is_paired && length(pair_subjects) >= 2L,
      ref_level = ref_lvl,
      tgt_level = tgt_lvl,
      ref_idx = ref_idx,
      tgt_idx = tgt_idx,
      pair_ref_cols = pair_ref_cols,
      pair_tgt_cols = pair_tgt_cols,
      n_pairs = as.integer(length(pair_subjects)),
      n_participants = as.integer(length(unique(sm$subject_id[!is.na(sm$subject_id) & nzchar(sm$subject_id)]))),
      n_samples = as.integer(ncol(mat))
    )
  }
  out
}

triomics_paired_explorer_html <- function(paired_blocks, config, loaded) {
  if (identical(as.character(config$audience %||% ""), "approved_aggregate")) return("")
  if (!length(paired_blocks)) return("")
  entries <- list()
  for (bid in names(paired_blocks)) {
    b <- paired_blocks[[bid]]
    if (!isTRUE(b$is_paired) || b$n_pairs < 2L) next
    ref_m <- b$matrix[, b$pair_ref_cols, drop = FALSE]
    tgt_m <- b$matrix[, b$pair_tgt_cols, drop = FALSE]
    for (i in seq_len(nrow(ref_m))) {
      r_vals <- as.numeric(ref_m[i, ])
      t_vals <- as.numeric(tgt_m[i, ])
      ok <- is.finite(r_vals) & is.finite(t_vals)
      if (sum(ok) < 2L) next
      r_ok <- round(r_vals[ok], 4L)
      t_ok <- round(t_vals[ok], 4L)
      d_ok <- t_ok - r_ok
      entries[[length(entries) + 1L]] <- list(
        b = bid,
        n = unname(as.character(b$labels[[b$feature_keys[[i]]]])),
        r = unname(r_ok),
        t = unname(t_ok),
        m = round(mean(d_ok), 4L),
        md = round(stats::median(d_ok), 4L),
        hi = as.integer(sum(d_ok > 1e-12)),
        eq = as.integer(sum(abs(d_ok) <= 1e-12)),
        lo = as.integer(sum(d_ok < -1e-12))
      )
    }
  }
  if (!length(entries)) return("")
  ord <- order(-vapply(entries, function(x) abs(x$m), numeric(1L)))
  entries <- entries[ord]
  first_b <- paired_blocks[[1L]]
  ref_lbl <- triomics_figure_clean_label(first_b$ref_level, max_chars = 32L)
  tgt_lbl <- triomics_figure_clean_label(first_b$tgt_level, max_chars = 32L)
  json_str <- jsonlite::toJSON(entries, auto_unbox = TRUE)
  json_str <- gsub("</", "<\\/", json_str, fixed = TRUE)
  paste0(
    "<section class=\"paired-explorer\" id=\"paired-feature-explorer\" style=\"border:1px solid #cbd5e1;border-radius:8px;padding:14px;margin:16px 0;background:#f8fafc;\">",
    "<h3 style=\"margin-top:0;\">Interactive Searchable Paired-Feature Explorer (", length(entries), " features)</h3>",
    "<p style=\"color:#475569;font-size:0.92em;margin-bottom:10px;\">Search any feature across all assays to inspect participant-level paired trajectories (",
    triomics_figure_escape(ref_lbl), " vs ", triomics_figure_escape(tgt_lbl),
    ") and paired changes around zero. Participant identifiers are withheld (anonymous pair indices only).</p>",
    "<div style=\"display:flex;gap:8px;flex-wrap:wrap;margin-bottom:10px;\">",
    "<input id=\"triomics-pf-search\" type=\"text\" placeholder=\"Search feature by ID or name...\" ",
    "style=\"flex:1;min-width:240px;padding:6px 10px;border:1px solid #94a3b8;border-radius:4px;\"/>",
    "<select id=\"triomics-pf-select\" style=\"flex:1;min-width:260px;padding:6px 10px;border:1px solid #94a3b8;border-radius:4px;\"></select>",
    "</div>",
    "<div id=\"triomics-pf-summary\" style=\"font-size:0.9em;margin-bottom:8px;color:#0f172a;font-weight:600;\"></div>",
    "<svg id=\"triomics-pf-svg\" viewBox=\"0 0 880 300\" style=\"width:100%;max-width:880px;height:auto;background:#ffffff;border:1px solid #e2e8f0;border-radius:4px;\"></svg>",
    "<script>(function(){",
    "var DATA=", json_str, ";",
    "var REF=", jsonlite::toJSON(ref_lbl, auto_unbox = TRUE), ";",
    "var TGT=", jsonlite::toJSON(tgt_lbl, auto_unbox = TRUE), ";",
    "var inp=document.getElementById('triomics-pf-search'),sel=document.getElementById('triomics-pf-select'),",
    "sum=document.getElementById('triomics-pf-summary'),svg=document.getElementById('triomics-pf-svg');",
    "if(!inp||!sel||!svg||!DATA.length)return;",
    "function esc(s){return String(s).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;');}",
    "function populate(q){q=(q||'').toLowerCase().trim();sel.innerHTML='';var hits=[];",
    "for(var i=0;i<DATA.length;i++){if(!q||DATA[i].n.toLowerCase().indexOf(q)>=0||DATA[i].b.toLowerCase().indexOf(q)>=0){hits.push(i);if(hits.length>=150)break;}}",
    "for(var j=0;j<hits.length;j++){var idx=hits[j],o=document.createElement('option');o.value=idx;",
    "o.textContent='['+DATA[idx].b+'] '+DATA[idx].n+' (mean '+(DATA[idx].m>=0?'+':'')+DATA[idx].m.toFixed(2)+')';sel.appendChild(o);}",
    "if(hits.length)render(hits[0]);else{sum.textContent='No matching feature.';svg.innerHTML='';}}",
    "function render(idx){var d=DATA[idx];if(!d)return;",
    "var n=d.r.length;sum.textContent='['+d.b+'] '+d.n+' | n = '+n+' pairs | Mean = '+(d.m>=0?'+':'')+d.m.toFixed(3)+' | Median = '+(d.md>=0?'+':'')+d.md.toFixed(3)+' | Higher: '+d.hi+', Equal: '+d.eq+', Lower: '+d.lo;",
    "var allv=d.r.concat(d.t),ymin=Math.min.apply(null,allv),ymax=Math.max.apply(null,allv);if(ymax<=ymin){ymin-=1;ymax+=1;}",
    "var pad=(ymax-ymin)*0.1;ymin-=pad;ymax+=pad;",
    "var deltas=[];for(var i=0;i<n;i++)deltas.push(d.t[i]-d.r[i]);",
    "var dmin=Math.min(0,Math.min.apply(null,deltas)),dmax=Math.max(0,Math.max.apply(null,deltas));if(dmax<=dmin){dmin-=1;dmax+=1;}",
    "var dpad=(dmax-dmin)*0.12;dmin-=dpad;dmax+=dpad;",
    "function y1(v){return 255-(v-ymin)/(ymax-ymin)*210;}",
    "function y2(v){return 255-(v-dmin)/(dmax-dmin)*210;}",
    "var h='<rect width=\"880\" height=\"300\" fill=\"#ffffff\"/>';",
    "h+='<text x=\"210\" y=\"22\" text-anchor=\"middle\" font-size=\"13\" font-weight=\"700\" fill=\"#0f172a\">Paired observations ('+esc(REF)+' vs '+esc(TGT)+')</text>';",
    "h+='<text x=\"650\" y=\"22\" text-anchor=\"middle\" font-size=\"13\" font-weight=\"700\" fill=\"#0f172a\">Individual paired changes (last - first)</text>';",
    "h+='<line x1=\"70\" y1=\"45\" x2=\"70\" y2=\"255\" stroke=\"#94a3b8\"/><line x1=\"70\" y1=\"255\" x2=\"360\" y2=\"255\" stroke=\"#94a3b8\"/>';",
    "h+='<text x=\"145\" y=\"275\" text-anchor=\"middle\" font-size=\"11\" fill=\"#334155\">'+esc(REF)+'</text>';",
    "h+='<text x=\"285\" y=\"275\" text-anchor=\"middle\" font-size=\"11\" fill=\"#334155\">'+esc(TGT)+'</text>';",
    "h+='<text x=\"64\" y=\"52\" text-anchor=\"end\" font-size=\"10\" fill=\"#475569\">'+ymax.toFixed(2)+'</text>';",
    "h+='<text x=\"64\" y=\"255\" text-anchor=\"end\" font-size=\"10\" fill=\"#475569\">'+ymin.toFixed(2)+'</text>';",
    "for(var i=0;i<n;i++){var col=deltas[i]>1e-12?'#b2182b':(deltas[i]<-1e-12?'#2166ac':'#94a3b8');",
    "h+='<line x1=\"145\" y1=\"'+y1(d.r[i]).toFixed(1)+'\" x2=\"285\" y2=\"'+y1(d.t[i]).toFixed(1)+'\" stroke=\"'+col+'\" stroke-opacity=\"0.45\" stroke-width=\"1.2\"/>';",
    "h+='<circle cx=\"145\" cy=\"'+y1(d.r[i]).toFixed(1)+'\" r=\"3.2\" fill=\"#56b4e9\" stroke=\"#1e293b\" stroke-width=\"0.5\"/>';",
    "h+='<circle cx=\"285\" cy=\"'+y1(d.t[i]).toFixed(1)+'\" r=\"3.2\" fill=\"#e69f00\" stroke=\"#1e293b\" stroke-width=\"0.5\"/>';}",
    "h+='<line x1=\"480\" y1=\"45\" x2=\"480\" y2=\"255\" stroke=\"#94a3b8\"/><line x1=\"480\" y1=\"255\" x2=\"830\" y2=\"255\" stroke=\"#94a3b8\"/>';",
    "var yz=y2(0);h+='<line x1=\"480\" y1=\"'+yz.toFixed(1)+'\" x2=\"830\" y2=\"'+yz.toFixed(1)+'\" stroke=\"#475569\" stroke-dasharray=\"4,3\" stroke-width=\"1.2\"/>';",
    "h+='<text x=\"474\" y=\"52\" text-anchor=\"end\" font-size=\"10\" fill=\"#475569\">'+dmax.toFixed(2)+'</text>';",
    "h+='<text x=\"474\" y=\"255\" text-anchor=\"end\" font-size=\"10\" fill=\"#475569\">'+dmin.toFixed(2)+'</text>';",
    "var sidx=deltas.map(function(v,i){return {v:v,i:i};}).sort(function(a,b){return a.v-b.v;});",
    "for(var k=0;k<n;k++){var x=495+(n>1?k*(320/(n-1)):160),yv=y2(sidx[k].v),col=sidx[k].v>1e-12?'#b2182b':(sidx[k].v<-1e-12?'#2166ac':'#64748b');",
    "h+='<line x1=\"'+x.toFixed(1)+'\" y1=\"'+yz.toFixed(1)+'\" x2=\"'+x.toFixed(1)+'\" y2=\"'+yv.toFixed(1)+'\" stroke=\"'+col+'\" stroke-width=\"1.4\" stroke-opacity=\"0.65\"/>';",
    "h+='<circle cx=\"'+x.toFixed(1)+'\" cy=\"'+yv.toFixed(1)+'\" r=\"3.5\" fill=\"'+col+'\"/>';}",
    "var ym=y2(d.m),ymd=y2(d.md);",
    "h+='<line x1=\"485\" y1=\"'+ym.toFixed(1)+'\" x2=\"825\" y2=\"'+ym.toFixed(1)+'\" stroke=\"#0f172a\" stroke-width=\"1.6\"/>';",
    "h+='<line x1=\"485\" y1=\"'+ymd.toFixed(1)+'\" x2=\"825\" y2=\"'+ymd.toFixed(1)+'\" stroke=\"#009e73\" stroke-dasharray=\"2,2\" stroke-width=\"1.4\"/>';",
    "h+='<text x=\"655\" y=\"275\" text-anchor=\"middle\" font-size=\"11\" fill=\"#334155\">Paired participants (sorted by change; solid = mean, dotted = median)</text>';",
    "svg.innerHTML=h;}",
    "inp.addEventListener('input',function(){populate(inp.value);});",
    "sel.addEventListener('change',function(){render(parseInt(sel.value,10));});",
    "populate('');",
    "})();</script></section>"
  )
}

triomics_render_figure_paired_change <- function(paired_blocks, data, config, loaded, figures_dir) {
  if (identical(as.character(config$audience %||% ""), "approved_aggregate")) {
    return(triomics_figure_suite_unavailable(
      "Participant-level paired change figure is withheld for the approved aggregate audience.",
      "D_FIGURE_AUDIENCE_WITHHELD"
    ))
  }
  pal <- triomics_figure_palette()
  pair_rows <- list()
  delta_rows <- list()
  ann_rows <- list()
  for (bid in names(paired_blocks)) {
    b <- paired_blocks[[bid]]
    if (!isTRUE(b$is_paired) || b$n_pairs < 2L) next
    hits <- triomics_figure_suite_top_features(data$block_results, bid, b$feature_keys, top_n = 1L, loaded = loaded)
    if (!nrow(hits)) next
    fk <- hits$feature_key[[1L]]
    idx <- match(fk, rownames(b$matrix))
    if (is.na(idx)) next
    r_vals <- as.numeric(b$matrix[idx, b$pair_ref_cols])
    t_vals <- as.numeric(b$matrix[idx, b$pair_tgt_cols])
    ok <- is.finite(r_vals) & is.finite(t_vals)
    if (sum(ok) < 2L) next
    r_ok <- r_vals[ok]
    t_ok <- t_vals[ok]
    d_ok <- t_ok - r_ok
    ord <- order(d_ok)
    feat_title <- paste0(bid, ": ", unname(b$labels[[fk]]))
    ref_clean <- triomics_figure_clean_label(b$ref_level, max_chars = 24L, wrap_width = 12L)
    tgt_clean <- triomics_figure_clean_label(b$tgt_level, max_chars = 24L, wrap_width = 12L)
    dir_chr <- ifelse(d_ok > 1e-12, "Higher", ifelse(d_ok < -1e-12, "Lower", "Equal"))
    n_p <- length(d_ok)
    pair_rows[[length(pair_rows) + 1L]] <- data.frame(
      feature = feat_title,
      pair_id = rep(seq_len(n_p), 2L),
      visit = factor(c(rep(ref_clean, n_p), rep(tgt_clean, n_p)), levels = c(ref_clean, tgt_clean)),
      value = c(r_ok, t_ok),
      direction = rep(dir_chr, 2L),
      stringsAsFactors = FALSE
    )
    delta_rows[[length(delta_rows) + 1L]] <- data.frame(
      feature = feat_title,
      rank_id = seq_len(n_p),
      delta = d_ok[ord],
      direction = dir_chr[ord],
      stringsAsFactors = FALSE
    )
    ann_rows[[length(ann_rows) + 1L]] <- data.frame(
      feature = feat_title,
      mean_d = mean(d_ok),
      median_d = stats::median(d_ok),
      label = sprintf("n = %d pairs | Mean = %+.2f | Median = %+.2f | Up/Eq/Dn: %d/%d/%d",
                      n_p, mean(d_ok), stats::median(d_ok),
                      sum(d_ok > 1e-12), sum(abs(d_ok) <= 1e-12), sum(d_ok < -1e-12)),
      stringsAsFactors = FALSE
    )
  }
  if (!length(pair_rows)) {
    return(triomics_figure_suite_unavailable("No complete paired features available for Figure 8."))
  }
  df_pair <- do.call(rbind, pair_rows)
  df_delta <- do.call(rbind, delta_rows)
  df_ann <- do.call(rbind, ann_rows)
  dir_cols <- c("Higher" = pal[["up"]], "Equal" = pal[["slate"]], "Lower" = pal[["down"]])

  p_left <- ggplot2::ggplot(df_pair, ggplot2::aes(x = .data$visit, y = .data$value,
                                                  group = .data$pair_id, color = .data$direction)) +
    ggplot2::geom_line(alpha = 0.5, linewidth = 0.55) +
    ggplot2::geom_point(size = 2.0, alpha = 0.85) +
    ggplot2::scale_color_manual(values = dir_cols) +
    ggplot2::facet_wrap(~ feature, scales = "free_y", ncol = 1L) +
    ggplot2::labs(title = "Paired observations across visits", x = NULL,
                  y = "Stage-A source-scale value", color = "Change direction") +
    triomics_figure_theme()

  p_right <- ggplot2::ggplot(df_delta, ggplot2::aes(x = .data$rank_id, y = .data$delta, color = .data$direction)) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.5) +
    ggplot2::geom_segment(ggplot2::aes(xend = .data$rank_id, y = 0, yend = .data$delta), alpha = 0.6, linewidth = 0.6) +
    ggplot2::geom_point(size = 2.2) +
    ggplot2::geom_hline(data = df_ann, ggplot2::aes(yintercept = .data$mean_d),
                        color = "#0f172a", linewidth = 0.65, inherit.aes = FALSE) +
    ggplot2::geom_hline(data = df_ann, ggplot2::aes(yintercept = .data$median_d),
                        color = pal[["teal"]], linetype = "dotted", linewidth = 0.65, inherit.aes = FALSE) +
    ggplot2::geom_text(data = df_ann, ggplot2::aes(x = Inf, y = Inf, label = .data$label),
                       hjust = 1.03, vjust = 1.4, size = 2.7, color = "#0f172a", fontface = "bold",
                       inherit.aes = FALSE) +
    ggplot2::scale_color_manual(values = dir_cols) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.1, 0.22))) +
    ggplot2::facet_wrap(~ feature, scales = "free_y", ncol = 1L) +
    ggplot2::labs(title = "Individual paired changes around zero",
                  subtitle = "Solid black line = mean; dotted teal line = median",
                  x = "Paired participant (sorted by change)", y = "Paired change (target - reference)",
                  color = "Change direction") +
    triomics_figure_theme()

  plot <- patchwork::wrap_plots(p_left, p_right, ncol = 2L, widths = c(0.9, 1.35)) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      title = "Figure 8. Paired-Feature Change Spotlight Across Assays",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"),
                             legend.position = "bottom")
    )
  pdf <- file.path(figures_dir, "fig8-paired-change.pdf")
  png <- file.path(figures_dir, "fig8-paired-change.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13.5, height = max(5.5, 3.0 * nrow(df_ann)))
  caption <- "Top-ranked paired feature per assay showing individual visit trajectories (A) and every participant's paired change around zero with mean, median, and pair counts (B)."
  explorer_html <- triomics_paired_explorer_html(paired_blocks, config, loaded)
  list(
    status = "available",
    pdf_path = pdf, png_path = png, caption = caption,
    html = paste0(
      triomics_figure_html_block("figure-8", "Figure 8. Paired-feature change spotlight", caption, png, "figures/fig8-paired-change.pdf"),
      explorer_html
    )
  )
}

triomics_render_figure_magnitude_consistency <- function(paired_blocks, data, loaded, figures_dir) {
  pal <- triomics_figure_palette()
  mag_rows <- list()
  con_rows <- list()
  for (bid in names(paired_blocks)) {
    b <- paired_blocks[[bid]]
    if (!isTRUE(b$is_paired) || b$n_pairs < 2L) next
    hits <- triomics_figure_suite_top_features(data$block_results, bid, b$feature_keys, top_n = 8L, loaded = loaded)
    if (!nrow(hits)) next
    for (i in seq_len(nrow(hits))) {
      fk <- hits$feature_key[[i]]
      r_idx <- match(fk, rownames(b$matrix))
      if (is.na(r_idx)) next
      r_vals <- as.numeric(b$matrix[r_idx, b$pair_ref_cols])
      t_vals <- as.numeric(b$matrix[r_idx, b$pair_tgt_cols])
      ok <- is.finite(r_vals) & is.finite(t_vals)
      if (sum(ok) < 2L) next
      d_ok <- t_vals[ok] - r_vals[ok]
      n_hi <- sum(d_ok > 1e-12)
      n_eq <- sum(abs(d_ok) <= 1e-12)
      n_lo <- sum(d_ok < -1e-12)
      n_tot <- length(d_ok)
      lbl <- unname(b$labels[[fk]])
      y_key <- paste0(bid, ":::", lbl)
      mag_rows[[length(mag_rows) + 1L]] <- data.frame(
        block_id = bid, y_key = y_key, label = lbl,
        mean_change = mean(d_ok), n_pairs = n_tot,
        direction = if (mean(d_ok) >= 0) "Higher" else "Lower",
        count_tag = sprintf("%d/%d/%d", n_hi, n_eq, n_lo),
        stringsAsFactors = FALSE
      )
      con_rows[[length(con_rows) + 1L]] <- data.frame(
        block_id = bid, y_key = y_key, label = lbl,
        category = factor(c("Higher", "Equal", "Lower"), levels = c("Higher", "Equal", "Lower")),
        prop = c(n_hi, n_eq, n_lo) / n_tot,
        count = c(n_hi, n_eq, n_lo),
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(mag_rows)) {
    return(triomics_figure_suite_unavailable("No paired blocks available for Figure 9."))
  }
  df_mag <- do.call(rbind, mag_rows)
  df_con <- do.call(rbind, con_rows)
  df_mag <- df_mag[order(df_mag$block_id, abs(df_mag$mean_change)), , drop = FALSE]
  y_levels <- unique(df_mag$y_key)
  y_map <- stats::setNames(df_mag$label, df_mag$y_key)
  df_mag$y_key <- factor(df_mag$y_key, levels = y_levels)
  df_con$y_key <- factor(df_con$y_key, levels = y_levels)
  n_pairs_txt <- paste(unique(df_mag$n_pairs), collapse = "/")

  p_mag <- ggplot2::ggplot(df_mag, ggplot2::aes(x = .data$y_key, y = .data$mean_change, fill = .data$direction)) +
    ggplot2::geom_hline(yintercept = 0, color = "#475569", linewidth = 0.45) +
    ggplot2::geom_col(width = 0.68, alpha = 0.9) +
    ggplot2::scale_x_discrete(labels = function(x) unname(y_map[x])) +
    ggplot2::scale_fill_manual(values = c("Higher" = pal[["up"]], "Lower" = pal[["down"]])) +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(~ block_id, scales = "free", ncol = 1L) +
    ggplot2::labs(title = "Mean paired change (magnitude)",
                  subtitle = paste0("n = ", n_pairs_txt, " complete pairs; source scale"),
                  x = NULL, y = "Mean paired change", fill = "Mean direction") +
    triomics_figure_theme()

  p_con <- ggplot2::ggplot(df_con, ggplot2::aes(x = .data$y_key, y = .data$prop, fill = .data$category)) +
    ggplot2::geom_col(width = 0.68, alpha = 0.9) +
    ggplot2::geom_text(
      data = df_mag,
      ggplot2::aes(x = .data$y_key, y = 1.03, label = .data$count_tag),
      hjust = 0, size = 2.6, color = "#1e293b", inherit.aes = FALSE
    ) +
    ggplot2::scale_x_discrete(labels = function(x) unname(y_map[x])) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1),
                                limits = c(0, 1.24), breaks = c(0, 0.25, 0.5, 0.75, 1)) +
    ggplot2::scale_fill_manual(values = c("Higher" = pal[["up"]], "Equal" = "#cbd5e1", "Lower" = pal[["down"]])) +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(~ block_id, scales = "free_y", ncol = 1L) +
    ggplot2::labs(title = "Participant direction consistency",
                  subtitle = "Counts on right: Higher / Equal / Lower",
                  x = NULL, y = "Share of paired participants", fill = "Participant change") +
    triomics_figure_theme() +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())

  plot <- patchwork::wrap_plots(p_mag, p_con, ncol = 2L, widths = c(1.15, 1.0)) +
    patchwork::plot_annotation(
      title = "Figure 9. Paired Change Magnitude and Participant Consistency Side by Side",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )
  pdf <- file.path(figures_dir, "fig9-magnitude-consistency.pdf")
  png <- file.path(figures_dir, "fig9-magnitude-consistency.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13.5, height = max(6.5, 0.35 * nrow(df_mag) + 2.5))
  caption <- "Mean paired change on the declared source scale (A) paired directly with participant-level direction consistency counts (Higher / Equal / Lower) for the same top-ranked features (B)."
  list(
    status = "available", pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-9", "Figure 9. Magnitude and consistency", caption, png, "figures/fig9-magnitude-consistency.pdf")
  )
}

triomics_render_figure_study_coverage <- function(paired_blocks, data, loaded, figures_dir) {
  if (!length(paired_blocks)) return(triomics_figure_suite_unavailable("No assay metadata for Figure 10."))
  pal <- triomics_figure_palette()
  c_ev <- loaded$d$inherited_evidence$integration_evidence$integrations %||% list()
  joint_n <- NA_integer_
  for (item in c_ev) {
    if (is.list(item) && identical(as.character(item$status %||% ""), "complete")) {
      sc <- triomics_figure_suite_matrix(item$common$scores)
      if (!is.null(sc)) {
        joint_n <- as.integer(nrow(sc))
        break
      }
    }
  }
  rows <- list()
  stage_order <- c("Participants in metadata", "Assay samples", "Complete pairs", "Joint multi-omics analysis")
  for (bid in names(paired_blocks)) {
    b <- paired_blocks[[bid]]
    n_part <- if (b$n_participants > 0L) b$n_participants else b$n_samples
    n_joint <- if (is.finite(joint_n)) joint_n else if (b$is_paired) b$n_pairs else b$n_samples
    vals <- c(n_part, b$n_samples, if (b$is_paired) b$n_pairs else NA_integer_, n_joint)
    keep <- is.finite(vals)
    rows[[length(rows) + 1L]] <- data.frame(
      block_id = bid,
      stage = factor(stage_order[keep], levels = rev(stage_order)),
      count = as.integer(vals[keep]),
      stringsAsFactors = FALSE
    )
  }
  df <- do.call(rbind, rows)
  block_pal <- unname(c(pal[["navy"]], pal[["teal"]], pal[["vermilion"]], pal[["amber"]], pal[["plum"]]))
  plot <- ggplot2::ggplot(df, ggplot2::aes(x = .data$stage, y = .data$count, fill = .data$block_id)) +
    ggplot2::geom_col(width = 0.62, alpha = 0.9, show.legend = FALSE) +
    ggplot2::geom_text(ggplot2::aes(label = .data$count), hjust = -0.25, size = 3.2, fontface = "bold", color = "#0f172a") +
    ggplot2::scale_fill_manual(values = rep(block_pal, length.out = length(unique(df$block_id)))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.2))) +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(~ block_id, nrow = 1L) +
    ggplot2::labs(
      title = "Study coverage and retention from intake to joint analysis",
      subtitle = "Counts verified directly from Stage-A metadata/assays and Stage-C integration scores",
      x = NULL, y = "Count (participants / samples / pairs)"
    ) +
    triomics_figure_theme()
  plot <- plot + patchwork::plot_annotation(
    title = "Figure 10. Study Coverage and Exclusions",
    tag_levels = "A",
    theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
  )
  pdf <- file.path(figures_dir, "fig10-study-coverage.pdf")
  png <- file.path(figures_dir, "fig10-study-coverage.png")
  triomics_figure_save_pair(plot, pdf, png, width = 12.5, height = 4.6)
  caption <- "Cohort coverage across participants, assay samples, complete paired observations, and units entering joint Stage-C multi-omics analysis."
  list(
    status = "available", pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-10", "Figure 10. Study coverage and exclusions", caption, png, "figures/fig10-study-coverage.pdf")
  )
}

triomics_render_figure_visit_map <- function(paired_blocks, figures_dir) {
  pal <- triomics_figure_palette()
  rows <- list()
  for (bid in names(paired_blocks)) {
    b <- paired_blocks[[bid]]
    if (!isTRUE(b$is_paired) || b$n_pairs < 2L) next
    ref_m <- b$matrix[, b$pair_ref_cols, drop = FALSE]
    tgt_m <- b$matrix[, b$pair_tgt_cols, drop = FALSE]
    r_mean <- rowMeans(ref_m, na.rm = TRUE)
    t_mean <- rowMeans(tgt_m, na.rm = TRUE)
    delta <- t_mean - r_mean
    ok <- is.finite(r_mean) & is.finite(t_mean)
    if (!any(ok)) next
    rk <- rank(-abs(delta[ok]), ties.method = "first")
    rows[[length(rows) + 1L]] <- data.frame(
      block_id = bid,
      label = unname(b$labels[b$feature_keys[ok]]),
      ref_mean = r_mean[ok],
      tgt_mean = t_mean[ok],
      delta = delta[ok],
      top_flag = rk <= 5L,
      stringsAsFactors = FALSE
    )
  }
  if (!length(rows)) return(triomics_figure_suite_unavailable("No paired blocks available for Figure 11."))
  df <- do.call(rbind, rows)
  first_b <- paired_blocks[[1L]]
  ref_lbl <- triomics_figure_clean_label(first_b$ref_level, max_chars = 28L)
  tgt_lbl <- triomics_figure_clean_label(first_b$tgt_level, max_chars = 28L)
  plot <- ggplot2::ggplot(df, ggplot2::aes(x = .data$ref_mean, y = .data$tgt_mean, color = .data$delta)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#64748b", linewidth = 0.5) +
    ggplot2::geom_point(alpha = 0.72, size = 1.6) +
    ggplot2::scale_color_gradient2(low = pal[["down"]], mid = pal[["neutral"]], high = pal[["up"]],
                                   midpoint = 0, name = "Mean change") +
    ggrepel::geom_label_repel(
      data = df[df$top_flag, , drop = FALSE],
      ggplot2::aes(label = .data$label), size = 2.5, fill = "white", alpha = 0.92,
      label.size = 0.2, box.padding = 0.35, min.segment.length = 0, max.overlaps = 18,
      seed = 1, color = "#0f172a", show.legend = FALSE
    ) +
    ggplot2::facet_wrap(~ block_id, scales = "free", nrow = 1L) +
    ggplot2::labs(
      title = paste0(ref_lbl, " vs ", tgt_lbl, " feature abundance map"),
      subtitle = "Dashed diagonal marks equality (y = x); top 5 absolute changers per assay are labeled",
      x = paste0("Mean value at ", ref_lbl), y = paste0("Mean value at ", tgt_lbl)
    ) +
    triomics_figure_theme() +
    patchwork::plot_annotation(
      title = "Figure 11. First-Visit Versus Last-Visit Feature Map",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )
  pdf <- file.path(figures_dir, "fig11-visit-feature-map.pdf")
  png <- file.path(figures_dir, "fig11-visit-feature-map.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13.5, height = 5.2)
  caption <- "Mean starting abundance versus mean final abundance across every measured feature per assay, with dashed equality line and labeled top movers."
  list(
    status = "available", pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-11", "Figure 11. First-visit vs last-visit feature map", caption, png, "figures/fig11-visit-feature-map.pdf")
  )
}

triomics_render_figure_participant_heatmap <- function(paired_blocks, data, config, loaded, figures_dir) {
  if (identical(as.character(config$audience %||% ""), "approved_aggregate")) {
    return(triomics_figure_suite_unavailable(
      "Participant-by-feature change heatmap is withheld for the approved aggregate audience.",
      "D_FIGURE_AUDIENCE_WITHHELD"
    ))
  }
  pal <- triomics_figure_palette()
  rows <- list()
  for (bid in names(paired_blocks)) {
    b <- paired_blocks[[bid]]
    if (!isTRUE(b$is_paired) || b$n_pairs < 2L) next
    hits <- triomics_figure_suite_top_features(data$block_results, bid, b$feature_keys, top_n = 6L, loaded = loaded)
    if (!nrow(hits)) next
    p_ids <- sprintf("P%02d", seq_len(b$n_pairs))
    mat_d <- b$matrix[hits$feature_key, b$pair_tgt_cols, drop = FALSE] -
      b$matrix[hits$feature_key, b$pair_ref_cols, drop = FALSE]
    col_ord <- order(colMeans(mat_d, na.rm = TRUE))
    p_ordered <- p_ids[col_ord]
    for (i in seq_len(nrow(hits))) {
      lbl <- unname(b$labels[[hits$feature_key[[i]]]])
      vals <- as.numeric(mat_d[i, col_ord])
      rows[[length(rows) + 1L]] <- data.frame(
        block_id = bid,
        feature = lbl,
        participant = factor(p_ordered, levels = p_ordered),
        delta = vals,
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) return(triomics_figure_suite_unavailable("No paired blocks available for Figure 12."))
  df <- do.call(rbind, rows)
  df <- df[is.finite(df$delta), , drop = FALSE]
  cap <- stats::quantile(abs(df$delta), probs = 0.96, na.rm = TRUE, names = FALSE)
  if (!is.finite(cap) || cap <= 0) cap <- max(abs(df$delta), 1)
  df$delta_capped <- pmax(-cap, pmin(cap, df$delta))

  plot <- ggplot2::ggplot(df, ggplot2::aes(x = .data$participant, y = .data$feature, fill = .data$delta_capped)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.25) +
    ggplot2::scale_fill_gradient2(low = pal[["down"]], mid = "#f8fafc", high = pal[["up"]],
                                  midpoint = 0, name = "Paired change\n(source scale)") +
    ggplot2::facet_wrap(~ block_id, scales = "free_y", ncol = 1L) +
    ggplot2::labs(
      title = "Participant-by-feature paired changes (last minus first visit)",
      subtitle = "Top 6 features per block ranked by |effect|; anonymous participant indices ordered by mean change",
      x = "Paired participant (anonymous index)", y = NULL
    ) +
    triomics_figure_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 7.5),
                   panel.grid.major = ggplot2::element_blank()) +
    patchwork::plot_annotation(
      title = "Figure 12. Participant-by-Feature Paired-Change Heatmap",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )
  pdf <- file.path(figures_dir, "fig12-participant-change-heatmap.pdf")
  png <- file.path(figures_dir, "fig12-participant-change-heatmap.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13.5, height = 9.0)
  caption <- "Participant-by-feature paired changes (target minus reference on source scale) across top-ranked features per block, revealing whether the same participants drive changes across features."
  list(
    status = "available", pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-12", "Figure 12. Participant-by-feature change heatmap", caption, png, "figures/fig12-participant-change-heatmap.pdf")
  )
}

triomics_render_figure_zero_patterns <- function(paired_blocks, figures_dir) {
  pal <- triomics_figure_palette()
  cats <- c("Nonzero at both", "Recorded zero at first only", "Recorded zero at last only", "Recorded zero at both")
  cat_cols <- c(
    "Nonzero at both" = pal[["navy"]],
    "Recorded zero at first only" = pal[["teal"]],
    "Recorded zero at last only" = pal[["amber"]],
    "Recorded zero at both" = "#cbd5e1"
  )
  assay_rows <- list()
  feat_rows <- list()
  for (bid in names(paired_blocks)) {
    b <- paired_blocks[[bid]]
    if (!isTRUE(b$is_paired) || b$n_pairs < 2L) next
    ref_m <- b$matrix[, b$pair_ref_cols, drop = FALSE]
    tgt_m <- b$matrix[, b$pair_tgt_cols, drop = FALSE]
    fin <- is.finite(ref_m) & is.finite(tgt_m)
    z1 <- fin & (ref_m == 0)
    z2 <- fin & (tgt_m == 0)
    c_nz <- sum(fin & !z1 & !z2)
    c_z1 <- sum(z1 & !z2)
    c_z2 <- sum(!z1 & z2)
    c_zb <- sum(z1 & z2)
    tot <- max(1L, c_nz + c_z1 + c_z2 + c_zb)
    assay_rows[[length(assay_rows) + 1L]] <- data.frame(
      block_id = bid,
      category = factor(cats, levels = cats),
      count = c(c_nz, c_z1, c_z2, c_zb),
      prop = c(c_nz, c_z1, c_z2, c_zb) / tot,
      stringsAsFactors = FALSE
    )
    f_z_total <- rowSums(z1 | z2)
    top_idx <- utils::head(order(-f_z_total, method = "radix"), 6L)
    top_idx <- top_idx[f_z_total[top_idx] > 0L]
    for (idx in top_idx) {
      lbl <- unname(b$labels[[b$feature_keys[[idx]]]])
      vals <- c(
        sum(fin[idx, ] & !z1[idx, ] & !z2[idx, ]),
        sum(z1[idx, ] & !z2[idx, ]),
        sum(!z1[idx, ] & z2[idx, ]),
        sum(z1[idx, ] & z2[idx, ])
      )
      feat_rows[[length(feat_rows) + 1L]] <- data.frame(
        block_id = bid,
        feature = lbl,
        category = factor(cats, levels = cats),
        count = vals,
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(assay_rows)) return(triomics_figure_suite_unavailable("No paired blocks available for Figure 13."))
  df_assay <- do.call(rbind, assay_rows)
  p_a <- ggplot2::ggplot(df_assay, ggplot2::aes(x = .data$block_id, y = .data$prop, fill = .data$category)) +
    ggplot2::geom_col(width = 0.62, alpha = 0.92) +
    ggplot2::scale_fill_manual(values = cat_cols) +
    ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    ggplot2::coord_flip() +
    ggplot2::labs(title = "Assay-level recorded-zero pair transitions",
                  subtitle = "Uses 'recorded zero' because laboratory origin (below LOD vs absence) is unresolved",
                  x = NULL, y = "Share of all feature-participant pairs", fill = NULL) +
    triomics_figure_theme()

  if (length(feat_rows)) {
    df_feat <- do.call(rbind, feat_rows)
    p_b <- ggplot2::ggplot(df_feat, ggplot2::aes(x = .data$feature, y = .data$count, fill = .data$category)) +
      ggplot2::geom_col(width = 0.68, alpha = 0.92) +
      ggplot2::scale_fill_manual(values = cat_cols) +
      ggplot2::coord_flip() +
      ggplot2::facet_wrap(~ block_id, scales = "free_y") +
      ggplot2::labs(title = "Most zero-rich features across visits",
                    x = NULL, y = "Number of paired participants", fill = NULL) +
      triomics_figure_theme()
    plot <- patchwork::wrap_plots(p_a, p_b, ncol = 1L, heights = c(0.75, 1.25)) +
      patchwork::plot_layout(guides = "collect") +
      patchwork::plot_annotation(
        title = "Figure 13. Recorded-Zero Patterns Across Paired Visits",
        tag_levels = "A",
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"),
                               legend.position = "bottom")
      )
    fig_h <- 8.2
  } else {
    plot <- p_a + patchwork::plot_annotation(
      title = "Figure 13. Recorded-Zero Patterns Across Paired Visits",
      tag_levels = "A",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 13, color = "#0f172a"))
    )
    fig_h <- 4.5
  }
  pdf <- file.path(figures_dir, "fig13-zero-patterns.pdf")
  png <- file.path(figures_dir, "fig13-zero-patterns.png")
  triomics_figure_save_pair(plot, pdf, png, width = 13, height = fig_h)
  caption <- "Distribution of paired observations across nonzero-both, recorded-zero-first-only, recorded-zero-last-only, and recorded-zero-both states."
  list(
    status = "available", pdf_path = pdf, png_path = png, caption = caption,
    html = triomics_figure_html_block("figure-13", "Figure 13. Recorded-zero patterns across visits", caption, png, "figures/fig13-zero-patterns.pdf")
  )
}

triomics_render_paired_extensions <- function(data, config, loaded, figures_dir) {
  required <- c("ggplot2", "patchwork", "ggrepel", "scales")
  if (!all(vapply(required, requireNamespace, logical(1L), quietly = TRUE))) {
    unavail <- triomics_figure_suite_unavailable("Missing ggplot2/patchwork/ggrepel/scales.", "D_FIGURE_PACKAGES_UNAVAILABLE")
    return(list(fig8 = unavail, fig9 = unavail, fig10 = unavail, fig11 = unavail, fig12 = unavail, fig13 = unavail))
  }
  paired_blocks <- triomics_paired_extract_blocks(data, config, loaded)
  if (!length(paired_blocks)) {
    unavail <- triomics_figure_suite_unavailable("No verified paired Stage-A blocks available.")
    return(list(fig8 = unavail, fig9 = unavail, fig10 = unavail, fig11 = unavail, fig12 = unavail, fig13 = unavail))
  }
  list(
    fig8 = triomics_render_figure_paired_change(paired_blocks, data, config, loaded, figures_dir),
    fig9 = triomics_render_figure_magnitude_consistency(paired_blocks, data, loaded, figures_dir),
    fig10 = triomics_render_figure_study_coverage(paired_blocks, data, loaded, figures_dir),
    fig11 = triomics_render_figure_visit_map(paired_blocks, figures_dir),
    fig12 = triomics_render_figure_participant_heatmap(paired_blocks, data, config, loaded, figures_dir),
    fig13 = triomics_render_figure_zero_patterns(paired_blocks, figures_dir)
  )
}
