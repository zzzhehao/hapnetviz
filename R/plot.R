#' Default color palette
.get_defcolor <- function() {
    c("#00496FFF", "#0F85A0FF", "#EDD746FF", "#ED8B00FF", "#DD4124FF")
}

#' Get Theme Colors
.get_haplo_color_theme <- function(mode = "lightts") {
    if (mode == "dark") {
        list(ink = "#FFFFFF", paper = "#222222", bg = "#121212")
    } else if (mode == "darkts") {
        list(ink = "#FFFFFF", paper = "#222222", bg = "transparent")
    } else if (mode == "light") {
        list(ink = "#000000", paper = "#FFFFFF", bg = "#FFFFFF")
    } else if (mode == "lightts") {
        list(ink = "#000000", paper = "#FFFFFF", bg = "transparent")
    }
}

#' Shared Base Theme for Standalone Legends
.get_legend_theme <- function(pal, ts) {
    list(
        ggplot2::theme_void(),
        ggplot2::theme(
            plot.background = ggplot2::element_rect(fill = pal$bg, color = NA),
            panel.background = ggplot2::element_rect(fill = pal$bg, color = NA),
            legend.position = c(0.5, 0.5), # Centers the legend cleanly
            legend.text = ggplot2::element_text(color = pal$ink, size = ts * 3),
            legend.title = ggplot2::element_text(color = pal$ink, face = "bold", size = ts * 3),
            legend.key = ggplot2::element_blank()
        )
    )
}

#' Get Size Ratios (Strictly separated Data vs Physical Scaling)
.get_haplo_size_theme <- function(scale_factor, text_size_pt = 10, theme = "metro") {
    
    # 1. DATA SPACE (Locked Constants)
    # These dictate the mathematical topology. By locking them, the network 
    # shape stays identical regardless of how much you zoom in or out.
    # (These are the exact values from your preferred scale_factor=0.5 layout)
    b <- 3; g <- 3; base_r <- 1.5; dl <- 2; ds <- 0.75; sb <- 0.5
    
    # 2. PHYSICAL SPACE (Scaled via scale_factor)
    # These dictate line thickness. They scale up/down with the canvas zoom.
    ew_mm <- 5 * scale_factor
    dw_mm <- 4.5 * scale_factor
    now_mm <- 5 * scale_factor
    
    list(
        b = b, g = g, base_r = base_r, dl = dl, ds = ds, sb = sb,
        ew = ew_mm, dw = dw_mm, now = now_mm,
    
        # text
        ts_pt = text_size_pt,
        ts_mm = text_size_pt / ggplot2::.pt # for ggplot
    )
}

#' Main Haplotype Network Plotting Function
# .plot_haplo_network <- function(
#     graph, shrink = 1, log_turn = 10, text_size_pt = 10,
#     step_log_base = 10, expand_step = 0.25, scale_factor = 0.5,
#     step_threshold = 5, group_vars = NULL, group_colors = NULL,
#     mutation_steps = "steps", theme_mode = "lightts", size_theme = "metro",
#     legend = FALSE, seed = NULL
# ) {   
#     pal <- .get_haplo_color_theme(theme_mode)
#     prep_g <- .profile_graph(graph)

#     # Initialize the perfectly separated layout engine
#     layout_args <- .get_haplo_size_theme(scale_factor, text_size_pt, theme = size_theme)
    
#     layout_g <- layout_metro_map(
#         prep_g, b = layout_args$b, g = layout_args$g, d = layout_args$d, 
#         shrink = shrink, base_r = layout_args$base_r, log_turn = log_turn, 
#         sb = layout_args$sb, mutation_steps = mutation_steps, 
#         step_log_base = step_log_base, expand_step = expand_step, seed = seed
#     )
    
#     nodes_data <- layout_g |> tidygraph::activate(nodes) |> tibble::as_tibble()
    
#     active_groups <- NULL
#     if (!is.null(group_vars)) active_groups <- intersect(group_vars, colnames(nodes_data))
    
#     layout_g <- layout_g |>
#         tidygraph::activate(edges) |>
#         dplyr::mutate(
#             is_large_mut = !!rlang::sym(mutation_steps) > step_threshold,
#             label_text = dplyr::if_else(is_large_mut, as.character(!!rlang::sym(mutation_steps)), NA_character_),
#             dash_steps = dplyr::if_else(is_large_mut, NA_integer_, as.integer(!!rlang::sym(mutation_steps))),
#             start_x = nodes_data$x[from], start_y = nodes_data$y[from],
#             end_x = nodes_data$x[to], end_y = nodes_data$y[to]
#         )
    
#     p <- ggraph::ggraph(layout_g, layout = 'manual', x = x, y = y) +
#         ggraph::geom_edge_link(width = layout_args$ew, color = pal$ink) +
#         geom_edge_dash(
#             ggplot2::aes(x = start_x, y = start_y, xend = end_x, yend = end_y, steps = dash_steps), 
#             data = ggraph::get_edges(), 
#             dl = layout_args$dl, dw = layout_args$dw, ds = layout_args$ds, color = pal$ink, na.rm = TRUE
#         ) +
#         ggplot2::geom_label(
#             ggplot2::aes(x = (start_x + end_x) / 2, y = (start_y + end_y) / 2, label = label_text),
#             data = ggraph::get_edges(), 
#             color = pal$ink, fill = pal$paper, size = layout_args$ts_mm, # Absolute Text MM
#             linewidth = layout_args$ew * 0.5, label.padding = ggplot2::unit(0.25, "lines"),
#             label.r = ggplot2::unit(0.5, "lines"), na.rm = TRUE
#         )
    
#     if (!is.null(active_groups) && length(active_groups) > 0) {
#         p <- p + scatterpie::geom_scatterpie(
#             data = nodes_data, ggplot2::aes(x = x, y = y, r = radius),
#             cols = active_groups, color = NA, linewidth = 0
#         ) +
#         ggraph::geom_node_circle(
#             ggplot2::aes(r = radius), fill = NA, color = pal$ink, linewidth = layout_args$now
#         ) +
#         ggplot2::coord_fixed()
        
#         if (!is.null(group_colors)) p <- p + ggplot2::scale_fill_manual(values = group_colors)
        
#     } else {
#         p <- p + ggraph::geom_node_circle(
#             ggplot2::aes(r = radius), fill = pal$paper, color = pal$ink, linewidth = layout_args$now
#         ) + ggplot2::coord_fixed()
#     }
    
#     p <- p + 
#         ggplot2::theme_void() +
#         ggplot2::theme(
#             plot.background = ggplot2::element_rect(fill = pal$bg, color = NA),
#             panel.background = ggplot2::element_rect(fill = pal$bg, color = NA),
#             legend.position = "none"
#         )
    
#     attr(p, "grid_span_x") <- max(nodes_data$x, na.rm = TRUE) - min(nodes_data$x, na.rm = TRUE)
#     attr(p, "grid_span_y") <- max(nodes_data$y, na.rm = TRUE) - min(nodes_data$y, na.rm = TRUE)
#     attr(p, "scale_factor") <- scale_factor
#     attr(p, "seed") <- attr(layout_g, "seed")
#     attr(p, "cost_curve") <- attr(layout_g, "cost_curve")
    
#     return(p)
# }

#' Generate Standalone Size Legend Plot
#' @export
.plot_size_legend <- function(
    base_r = 1.5, log_turn = 10, ts_pt = 10, ts_mm = 3.5, now = 2.5, 
    theme_mode = "light", scale_factor = 0.5, margin_cm = 5
) {
    pal <- .get_haplo_color_theme(theme_mode)
    
    r1 <- 1.0 * base_r
    r10 <- base_r * (1 + log(10, base = log_turn))
    
    nodes_df <- data.frame(
        name = c("10 samples", "1 sample"), radius = c(r10, r1),
        x = c(0, 0), y = c(0, -r10 + r1)
    )
    
    dummy_g <- tidygraph::tbl_graph(nodes = nodes_df, edges = data.frame(from = integer(0), to = integer(0)))
    
    # Mathematical Virtual Conversions: 1 Data Unit = scale_factor cm.
    text_h_data <- (ts_mm / 10) / scale_factor
    
    # Approximate the physical width of "10 samples" into data units
    # (10 chars * roughly 0.55 width-to-height ratio)
    text_w_data <- (10 * (ts_mm / 10) * 0.55) / scale_factor 
    
    # NEW: User requested tighter padding
    pad <- text_h_data * 0.5 
    
    labels_df <- data.frame(
        x = c(0, 0), y = c(r10 + pad, -r10 - pad),
        label = c("10 samples", "1 sample"), vjust = c(0, 1) 
    )
    
    # NEW: Smart Canvas limits taking maximum of circle radius or text width
    x_limit <- max(r10 * 1.5, text_w_data / 2)
    x_buffer <- text_h_data * 0.5 # Small breathing room
    
    x_min <- -x_limit - x_buffer
    x_max <- x_limit + x_buffer
    y_min <- -r10 - pad - text_h_data * 1.2
    y_max <- r10 + pad + text_h_data * 1.2
    
    span_x <- x_max - x_min
    span_y <- y_max - y_min
    
    p <- ggraph::ggraph(dummy_g, layout = 'manual', x = x, y = y) +
        ggraph::geom_node_circle(ggplot2::aes(r = radius), color = pal$ink, linewidth = now, fill = NA) +
        ggplot2::geom_text(data = labels_df, ggplot2::aes(x = x, y = y, label = label, vjust = vjust),
                           color = pal$ink, size = ts_mm) +
        ggplot2::coord_fixed(xlim = c(x_min, x_max), ylim = c(y_min, y_max), expand = FALSE) +
        .get_legend_theme(pal, ts_pt) +
        ggplot2::theme(plot.margin = ggplot2::margin(margin_cm, margin_cm, margin_cm, margin_cm, "cm"))
    
    attr(p, "legend_width") <- (span_x * scale_factor) + (margin_cm * 2)
    attr(p, "legend_height") <- (span_y * scale_factor) + (margin_cm * 2)
    
    return(p)
}

#' Generate Standalone Group Legend Plot (Manually Drawn for Scale Parity)
#' @export
.plot_haplo_legend <- function(
    group_vars, group_colors = NULL, theme_mode = "light", title = "Populations", 
    ts_pt = 10, ts_mm = 3.5, base_r = 1.5, now = 2.5, scale_factor = 0.5, margin_cm = 2
) {
    pal <- .get_haplo_color_theme(theme_mode)
    
    n_items <- length(group_vars)
    max_char <- max(nchar(group_vars), na.rm = TRUE)
    title_char <- nchar(title)
    
    # Mathematical Virtual Conversions into Data Units
    text_h_data <- (ts_mm / 10) / scale_factor
    text_w_data <- (max_char * (ts_mm / 10) * 0.55) / scale_factor
    title_w_data <- (title_char * (ts_mm / 10) * 0.6) / scale_factor
    
    # Dynamic Spacing: Ensures circles don't overlap, and text has enough vertical room
    step_y <- max(base_r * 2.5, text_h_data * 1.5)
    
    # Build Manual Data Frames for shapes and text
    nodes_df <- data.frame(
        x0 = rep(0, n_items),
        y0 = -seq(0, by = step_y, length.out = n_items),
        r = rep(base_r, n_items),
        Group = factor(group_vars, levels = group_vars)
    )
    
    labels_df <- data.frame(
        x = base_r * 1.5,
        y = nodes_df$y0,
        label = group_vars
    )
    
    title_y <- base_r * 1.5 + text_h_data
    
    p <- ggplot2::ggplot() +
        # Draw explicit, mathematically sized circles
        # show.legend = FALSE stops ggplot from generating a duplicate legend!
        ggforce::geom_circle(
            data = nodes_df, ggplot2::aes(x0 = x0, y0 = y0, r = r, fill = Group),
            color = pal$ink, linewidth = now, show.legend = FALSE 
        ) +
        # Draw explicit text alongside them
        ggplot2::geom_text(
            data = labels_df, ggplot2::aes(x = x, y = y, label = label),
            color = pal$ink, size = ts_mm, hjust = 0, vjust = 0.5
        ) +
        # Draw Title
        ggplot2::geom_text(
            ggplot2::aes(x = -base_r, y = title_y, label = title),
            color = pal$ink, size = ts_mm * 1.2, fontface = "bold", hjust = 0, vjust = 0
        ) +
        # Lock the Bounding Box limits exactly
        ggplot2::coord_fixed(
            xlim = c(-base_r * 1.5, max(base_r * 1.5 + text_w_data, -base_r + title_w_data)),
            ylim = c(min(nodes_df$y0) - base_r * 1.5, title_y + text_h_data * 1.5),
            expand = FALSE
        ) +
        .get_legend_theme(pal, ts_pt) +
        ggplot2::theme(
            plot.margin = ggplot2::margin(margin_cm, margin_cm, margin_cm, margin_cm, "cm"),
            legend.position = "none" # Completely hides any leftover automatic legends
        )
        
    if (!is.null(group_colors)) p <- p + ggplot2::scale_fill_manual(values = group_colors)
    
    # Calculate physical boundaries for the exporter function
    span_x <- max(base_r * 1.5 + text_w_data, -base_r + title_w_data) - (-base_r * 1.5)
    span_y <- (title_y + text_h_data * 1.5) - (min(nodes_df$y0) - base_r * 1.5)
    
    attr(p, "legend_width") <- (span_x * scale_factor) + (margin_cm * 2)
    attr(p, "legend_height") <- (span_y * scale_factor) + (margin_cm * 2) 
    
    return(p)
}

#' Export Haplotype Network
#' @export
.save_haplo_network <- function(plot, filename, margin_cm = 2, ...) {
    span_x <- attr(plot, "grid_span_x")
    span_y <- attr(plot, "grid_span_y")
    scale_factor <- attr(plot, "scale_factor")
    
    if (is.null(span_x) || is.null(span_y)) stop("Missing span attributes. Use .plot_haplo_network.")
    
    physical_width <- max((span_x * scale_factor) + (margin_cm * 2), 10)
    physical_height <- max((span_y * scale_factor) + (margin_cm * 2), 10)
    
    message(sprintf("Exporting %s: %.2f cm x %.2f cm", basename(filename), physical_width, physical_height))
    
    ggplot2::ggsave(
        filename = filename, plot = plot,
        width = physical_width, height = physical_height,
        units = "cm", limitsize = FALSE, ...
    )
}

#' Main Haplotype Network Plotting Function
#' @export
.plot_haplo_network <- function(
    graph, shrink = 1, log_turn = 10, text_size_pt = 10,
    step_log_base = 10, expand_step = 0.25, scale_factor = 0.5,
    step_threshold = 5, group_vars = NULL, group_colors = NULL,
    mutation_steps = "steps", theme_mode = "lightts", size_theme = "metro",
    legend = FALSE, seed = NULL, orient_plot = TRUE, aspect_ratio = 1, explore_n = 5, ...
) {   
    pal <- .get_haplo_color_theme(theme_mode)
    prep_g <- .profile_graph(graph)

    # Initialize the perfectly separated layout engine
    layout_args <- .get_haplo_size_theme(scale_factor, text_size_pt, theme = size_theme)
    
    layout_g <- layout_metro_map(
        prep_g, b = layout_args$b, g = layout_args$g, d = layout_args$d, 
        shrink = shrink, base_r = layout_args$base_r, log_turn = log_turn, 
        sb = layout_args$sb, mutation_steps = mutation_steps, 
        step_log_base = step_log_base, expand_step = expand_step, seed = seed,
        aspect_ratio = aspect_ratio,
        explore_n = explore_n, step_threshold = step_threshold, ...
    )
    
    nodes_data <- layout_g |> tidygraph::activate(nodes) |> tibble::as_tibble()
    
    active_groups <- NULL
    if (!is.null(group_vars)) active_groups <- intersect(group_vars, colnames(nodes_data))
    
    layout_g <- layout_g |>
        tidygraph::activate(edges) |>
        dplyr::mutate(
            is_large_mut = !!rlang::sym(mutation_steps) > step_threshold,
            label_text = dplyr::if_else(is_large_mut, as.character(!!rlang::sym(mutation_steps)), NA_character_),
            dash_steps = dplyr::if_else(is_large_mut, NA_integer_, as.integer(!!rlang::sym(mutation_steps))),
            start_x = nodes_data$x[from], start_y = nodes_data$y[from],
            end_x = nodes_data$x[to], end_y = nodes_data$y[to]
        )
    
    p <- ggraph::ggraph(layout_g, layout = 'manual', x = x, y = y) +
        ggraph::geom_edge_link(width = layout_args$ew, color = pal$ink) +
        geom_edge_dash(
            ggplot2::aes(x = start_x, y = start_y, xend = end_x, yend = end_y, steps = dash_steps), 
            data = ggraph::get_edges(), 
            dl = layout_args$dl, dw = layout_args$dw, ds = layout_args$ds, color = pal$ink, na.rm = TRUE
        ) +
        ggplot2::geom_label(
            ggplot2::aes(x = (start_x + end_x) / 2, y = (start_y + end_y) / 2, label = label_text),
            data = ggraph::get_edges(), 
            color = pal$ink, fill = pal$paper, size = layout_args$ts_mm, # Absolute Text MM
            linewidth = layout_args$ew * 0.5, label.padding = ggplot2::unit(0.25, "lines"),
            label.r = ggplot2::unit(0.5, "lines"), na.rm = TRUE
        )
    
    if (!is.null(active_groups) && length(active_groups) > 0) {
        p <- p + scatterpie::geom_scatterpie(
            data = nodes_data, ggplot2::aes(x = x, y = y, r = radius),
            cols = active_groups, color = NA, linewidth = 0
        ) +
        ggraph::geom_node_circle(
            ggplot2::aes(r = radius), fill = NA, color = pal$ink, linewidth = layout_args$now
        ) +
        ggplot2::coord_fixed()
        
        if (!is.null(group_colors)) p <- p + ggplot2::scale_fill_manual(values = group_colors)
        
    } else {
        p <- p + ggraph::geom_node_circle(
            ggplot2::aes(r = radius), fill = pal$paper, color = pal$ink, linewidth = layout_args$now
        ) + ggplot2::coord_fixed()
    }
    
    # Optional Layer: Print Node ID for orientation
    if (orient_plot && "id" %in% colnames(nodes_data)) {
        po <- p + ggraph::geom_node_text(
            ggplot2::aes(label = id), 
            color = pal$ink, 
            size = layout_args$ts_mm, 
            repel = TRUE, 
            max.overlaps = Inf
        )
    } else {
        po <- p
    }

    add_theme_attr <- function(p) {
        p <- p + 
            ggplot2::theme_void() +
            ggplot2::theme(
                plot.background = ggplot2::element_rect(fill = pal$bg, color = NA),
                panel.background = ggplot2::element_rect(fill = pal$bg, color = NA),
                legend.position = "none"
            )
        
        attr(p, "grid_span_x") <- max(nodes_data$x, na.rm = TRUE) - min(nodes_data$x, na.rm = TRUE)
        attr(p, "grid_span_y") <- max(nodes_data$y, na.rm = TRUE) - min(nodes_data$y, na.rm = TRUE)
        attr(p, "scale_factor") <- scale_factor
        attr(p, "seed") <- attr(layout_g, "seed")
        attr(p, "cost_curve") <- attr(layout_g, "cost_curve")
        return(p)
    }
    
    p <- add_theme_attr(p)
    po <- add_theme_attr(po)
    
    return(list(p = p, po = po))
}


#' Single Network Unified Export Interface
#' @description A high-level wrapper that automatically renders a network, calculates 
#' physical dimensions, and separately exports the graph, group legend, and size legend.
#' @export
export_haplo_network <- function(
    graph, filename_prefix = "haplo", output_dir = "haplo_outputs", ext = "png",
    group_vars = NULL, group_colors = .get_defcolor(), legend_title = "Populations", margin_cm = 2, 
    plot_args = list(scale_factor = 0.5, theme_mode = "lightts", text_size_pt = 10, aspect_ratio = 1, explore_n = 5)
) {
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
    if (is.null(group_vars)) group_vars <- attr(graph, "group_vars")
    
    # Resolve theming defaults
    scale_factor <- ifelse(is.null(plot_args$scale_factor), 0.5, plot_args$scale_factor)
    size_theme <- ifelse(is.null(plot_args$size_theme), "metro", plot_args$size_theme)
    text_size_pt <- ifelse(is.null(plot_args$text_size_pt), 10, plot_args$text_size_pt)
    theme_mode <- ifelse(is.null(plot_args$theme_mode), "lightts", plot_args$theme_mode)
    aspect_ratio <- ifelse(is.null(plot_args$aspect_ratio), 1, plot_args$aspect_ratio)
    explore_n <- ifelse(is.null(plot_args$explore_n), 5, plot_args$explore_n)
    
    # Parse Colors
    if (!is.null(group_vars)) {
        if (length(group_colors) != length(group_vars) || !all(group_vars %in% names(group_colors))) {
        group_colors <- zhutilsr::paletten(group_colors, length(group_vars))
        names(group_colors) <- group_vars
        }
    }
    
    current_plot_args <- utils::modifyList(plot_args, list(
        graph = graph, group_vars = group_vars, group_colors = group_colors, legend = FALSE, explore_n = explore_n
    ))
    
    p <- do.call(.plot_haplo_network, current_plot_args)
    
    .save_haplo_network(
        plot = p$p, 
        filename = file.path(output_dir, paste0(filename_prefix, "_network.", ext)),
        margin_cm = margin_cm
    )

    .save_haplo_network(
        plot = p$po, 
        filename = file.path(output_dir, paste0(filename_prefix, "_network_labeled.", ext)),
        margin_cm = margin_cm
    )
    
    # Fetch physical properties used during the run for perfect legend sizing
    layout_args <- .get_haplo_size_theme(scale_factor, theme = size_theme)
    legend_theme <- ifelse(theme_mode %in% c("lightts", "darkts"), "lightts", theme_mode)

    print(legend_theme) # debug
    
    # 2. Export Size Legend
    message("Exporting size legend...")
    size_leg <- .plot_size_legend(
        base_r = layout_args$base_r, log_turn = 10, 
        ts_pt = layout_args$ts_pt, ts_mm = layout_args$ts_mm, 
        now = layout_args$now, theme_mode = legend_theme,
        scale_factor = scale_factor, margin_cm = margin_cm 
    )
    
    ggplot2::ggsave(
        filename = file.path(output_dir, paste0(filename_prefix, "_Size_Legend.", ext)),
        plot = size_leg, width = attr(size_leg, "legend_width"), height = attr(size_leg, "legend_height"), 
        units = "cm", bg = "transparent" 
    )
    
    # 3. Export Group Legend (if applicable)
    if (!is.null(group_vars)) {
        message("Exporting group legend...")
        grp_leg <- .plot_haplo_legend(
            group_vars = group_vars, group_colors = group_colors, theme_mode = legend_theme,
            title = legend_title, ts_pt = layout_args$ts_pt, ts_mm = layout_args$ts_mm, base_r = layout_args$base_r, now = layout_args$now,
            scale_factor = scale_factor, margin_cm = margin_cm
        )
        
        ggplot2::ggsave(
            filename = file.path(output_dir, paste0(filename_prefix, "_Group_Legend.", ext)),
            plot = grp_leg, width = attr(grp_leg, "legend_width"), height = attr(grp_leg, "legend_height"), 
            units = "cm", bg = "transparent" 
        )
    }
    
    message("Export complete!")
    invisible(p$p)
}


#' Export a Series of Haplotype Networks (Batch Wrapper)
#' @export
export_haplo_series <- function(
    graphs_list, output_dir = "haplo_outputs", group_vars = NULL, 
    group_colors = .get_defcolor(), legend_title = "Populations", ext = "png",
    plot_args = list(scale_factor = 0.5, theme_mode = "lightts", text_size_pt = 10, aspect_ratio = 1, explore_n = 5),
    save_args = list(margin_cm = 2)
) {
    if (!is.null(group_vars)) {
        if (length(group_colors) != length(group_vars) || !all(group_vars %in% names(group_colors))) {
            group_colors <- zhutilsr::paletten(group_colors, length(group_vars))
            names(group_colors) <- group_vars
        }
    }
  
    if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
    if (is.null(group_vars)) group_vars <- attr(graph, "group_vars")
    
    scale_factor <- ifelse(is.null(plot_args$scale_factor), 0.5, plot_args$scale_factor)
    size_theme <- ifelse(is.null(plot_args$size_theme), "metro", plot_args$size_theme)
    text_size_pt <- ifelse(is.null(plot_args$text_size_pt), 10, plot_args$text_size_pt)
    aspect_ratio <- ifelse(is.null(plot_args$aspect_ratio), 1, plot_args$aspect_ratio)
    explore_n <- ifelse(is.null(plot_args$explore_n), 5, plot_args$explore_n) # NEW PARSER
    
    layout_args <- .get_haplo_size_theme(scale_factor, text_size_pt, theme = size_theme)
    
    purrr::iwalk(graphs_list, function(graph, name) {
        
        current_plot_args <- utils::modifyList(plot_args, list(
            graph = graph, group_vars = group_vars, group_colors = group_colors, 
            legend = FALSE, orient_plot = TRUE,
            explore_n = explore_n, aspect_ratio = aspect_ratio # Forcibly insert parsed defaults
        ))
        
        plots <- do.call(.plot_haplo_network, current_plot_args)
        
        current_save_args <- utils::modifyList(save_args, list(
            plot = plots$p, filename = file.path(output_dir, paste0(name, "_network.", ext))
        ))
        do.call(.save_haplo_network, current_save_args)
        
        current_save_args_lab <- utils::modifyList(save_args, list(
            plot = plots$po, filename = file.path(output_dir, paste0(name, "_network_labeled.", ext))
        ))
        do.call(.save_haplo_network, current_save_args_lab)
    })
    
    margin_cm <- ifelse(is.null(save_args$margin_cm), 2, save_args$margin_cm)
    
    if (!is.null(group_vars)) {
        message("Exporting dynamically scaled shared legend...")
        legend_plot <- .plot_haplo_legend(
            group_vars = group_vars, group_colors = group_colors, 
            theme_mode = ifelse(is.null(plot_args$theme_mode), "light", plot_args$theme_mode),
            ts_pt = layout_args$ts_pt, ts_mm = layout_args$ts_mm, 
            base_r = layout_args$base_r, title = legend_title, now = layout_args$now,
            scale_factor = scale_factor, margin_cm = margin_cm 
        )
        
        ggplot2::ggsave(
            filename = file.path(output_dir, paste0("Shared_Legend.", ext)),
            plot = legend_plot, 
            width = attr(legend_plot, "legend_width"), height = attr(legend_plot, "legend_height"), 
            units = "cm", bg = "transparent" 
        )
    }
    
    message("Exporting size legend...")
    size_legend_plot <- .plot_size_legend(
        base_r = layout_args$base_r, log_turn = 10, 
        ts_pt = layout_args$ts_pt, ts_mm = layout_args$ts_mm,
        now = layout_args$now, 
        theme_mode = ifelse(is.null(plot_args$theme_mode), "light", plot_args$theme_mode),
        scale_factor = scale_factor, margin_cm = margin_cm 
    )
    
    ggplot2::ggsave(
        filename = file.path(output_dir, paste0("Size_Legend.", ext)),
        plot = size_legend_plot, 
        width = attr(size_legend_plot, "legend_width"), height = attr(size_legend_plot, "legend_height"), 
        units = "cm", bg = "transparent" 
    )
    
    message("Batch export complete!")
}

#' Export MCMC Optimization Animation (GIF)
#' @description Visually traces the MCMC simulated annealing process.
#' @export
export_haplo_animation <- function(
    graph, output_file = "haplo_evolution.gif",
    fps = 20, record_step = 20,
    group_vars = NULL, group_colors = .get_defcolor(), 
    plot_args = list(mutation_steps = "step", scale_factor = 0.5, theme_mode = "lightts", text_size_pt = 10, max_layout_iters = 5000, aspect_ratio = 1, seed = 1)
) {
    if (!requireNamespace("gifski", quietly = TRUE)) {
        stop("The 'gifski' package is required to compile animations. Please run: install.packages('gifski')")
    }
    
    # 1. Fortify the input: Ensure 'graph' is actually a tbl_graph
    if (!inherits(graph, "tbl_graph")) {
        message("Input graph is not a tbl_graph. Attempting to convert...")
        graph <- tidygraph::as_tbl_graph(graph)
    }

    if (is.null(group_vars)) group_vars <- attr(graph, "group_vars")
    
    # 2. Setup & Arguments
    scale_factor <- ifelse(is.null(plot_args$scale_factor), 0.5, plot_args$scale_factor)
    size_theme <- ifelse(is.null(plot_args$size_theme), "metro", plot_args$size_theme)
    text_size_pt <- ifelse(is.null(plot_args$text_size_pt), 10, plot_args$text_size_pt)
    theme_mode <- ifelse(is.null(plot_args$theme_mode), "lightts", plot_args$theme_mode)
    aspect_ratio <- ifelse(is.null(plot_args$aspect_ratio), 1, plot_args$aspect_ratio)
    mutation_steps <- ifelse(is.null(plot_args$mutation_steps), "step", plot_args$mutation_steps)

    # 3. Parse Colors
    if (!is.null(group_vars)) {
        if (length(group_colors) != length(group_vars) || !all(group_vars %in% names(group_colors))) {
            group_colors <- zhutilsr::paletten(group_colors, length(group_vars))
            names(group_colors) <- group_vars
        }
    }

    current_plot_args <- utils::modifyList(plot_args, list(
        graph = graph, group_vars = group_vars, group_colors = group_colors, legend = FALSE
    ))
    
    layout_args <- .get_haplo_size_theme(scale_factor, text_size_pt, theme = size_theme)
    
    # Pre-profile the graph to avoid repeated calls in the layout engine
    prep_g <- .profile_graph(graph)
    
    # 4. Run Engine in Record Mode
    message(sprintf("Running layout for %d iterations to generate animation frames...", current_plot_args$max_layout_iters))
    layout_g <- layout_metro_map(
        prep_g, 
        b = layout_args$b, 
        g = layout_args$g, 
        d = layout_args$d, 
        base_r = layout_args$base_r, 
        sb = layout_args$sb, 
        mutation_steps = current_plot_args$mutation_steps, 
        max_layout_iters = current_plot_args$max_layout_iters, 
        aspect_ratio = current_plot_args$aspect_ratio,
        record_history = TRUE, 
        record_step = record_step, 
        seed = current_plot_args$seed,
        step_threshold = ifelse(is.null(current_plot_args$step_threshold), 5, current_plot_args$step_threshold) # NEW
    )
    
    history <- attr(layout_g, "history")
    if (is.null(history) || length(history) == 0) stop("History failed to record.")
    message(sprintf("Captured %d frames. Calculating Global Camera Limits...", length(history)))
    
    # 3. Calculate Global Camera Bounding Box (So the GIF is completely stable)
    global_x_min <- min(sapply(history, function(h) min(h$x)))
    global_x_max <- max(sapply(history, function(h) max(h$x)))
    global_y_min <- min(sapply(history, function(h) min(h$y)))
    global_y_max <- max(sapply(history, function(h) max(h$y)))
    
    span_x <- global_x_max - global_x_min
    span_y <- global_y_max - global_y_min
    
    # Add 10% breathing room to the edges
    # global_x_min <- global_x_min - (span_x * 0.1); global_x_max <- global_x_max + (span_x * 0.1)
    # global_y_min <- global_y_min - (span_y * 0.1); global_y_max <- global_y_max + (span_y * 0.1)
    
    nodes_data <- layout_g |> tidygraph::activate(nodes) |> tibble::as_tibble()
    active_groups <- NULL
    if (!is.null(group_vars)) active_groups <- intersect(group_vars, colnames(nodes_data))
    
    temp_dir <- tempfile(pattern = "haplo_frames_")
    dir.create(temp_dir)
    png_files <- character(length(history))

    pal <- .get_haplo_color_theme(theme_mode)
    
    message("Rendering frames to disk (this will take a moment)...")
    pb <- cli::cli_progress_bar("Rendering frames ... ", total = length(history))
    
    # 4. Loop & Render
    for (i in seq_along(history)) {
        h <- history[[i]]
        
        # Inject the historical coordinates into the graph
        nodes_data$x <- h$x
        nodes_data$y <- h$y
        
        frame_g <- layout_g |>
            tidygraph::activate(nodes) |>
            dplyr::mutate(x = nodes_data$x, y = nodes_data$y) |>
            tidygraph::activate(edges) |>
            dplyr::mutate(
                start_x = nodes_data$x[from], start_y = nodes_data$y[from],
                end_x = nodes_data$x[to], end_y = nodes_data$y[to],
                is_large_mut = !!rlang::sym(mutation_steps) > 5,
                label_text = dplyr::if_else(is_large_mut, as.character(!!rlang::sym(mutation_steps)), NA_character_),
                dash_steps = dplyr::if_else(is_large_mut, NA_integer_, as.integer(!!rlang::sym(mutation_steps)))
            )
            
        p <- ggraph::ggraph(frame_g, layout = 'manual', x = x, y = y) +
            ggraph::geom_edge_link(width = layout_args$ew, color = pal$ink) +
            geom_edge_dash(
                ggplot2::aes(x = start_x, y = start_y, xend = end_x, yend = end_y, steps = dash_steps), 
                data = ggraph::get_edges(), dl = layout_args$dl, dw = layout_args$dw, ds = layout_args$ds, color = pal$ink, na.rm = TRUE
            ) +
            ggplot2::geom_label(
                ggplot2::aes(x = (start_x + end_x) / 2, y = (start_y + end_y) / 2, label = label_text),
                data = ggraph::get_edges(), color = pal$ink, fill = pal$paper, size = layout_args$ts_mm, 
                linewidth = layout_args$ew * 0.5, label.padding = ggplot2::unit(0.25, "lines"), label.r = ggplot2::unit(0.5, "lines"), na.rm = TRUE
            )
            
        if (!is.null(active_groups) && length(active_groups) > 0) {
            p <- p + scatterpie::geom_scatterpie(data = nodes_data, ggplot2::aes(x = x, y = y, r = radius), cols = active_groups, color = NA, linewidth = 0) +
                ggraph::geom_node_circle(ggplot2::aes(r = radius), fill = NA, color = pal$ink, linewidth = layout_args$now)
            if (!is.null(group_colors)) p <- p + ggplot2::scale_fill_manual(values = group_colors)
        } else {
            p <- p + ggraph::geom_node_circle(ggplot2::aes(r = radius), fill = pal$paper, color = pal$ink, linewidth = layout_args$now)
        }
        
        # Add the tracking overlay
        annot_text <- sprintf("Iteration: %d\nCost: %.0f", h$iter, h$cost)
        p <- p + ggplot2::annotate(
            "text", x = global_x_max*0.1, y = global_y_max*0.9, label = annot_text,
            hjust = 0, vjust = 1, size = layout_args$ts_mm * 8, color = pal$ink, fontface = "bold"
        )
        
        # Lock the camera and theme
        p <- p + 
            ggplot2::coord_fixed(xlim = c(global_x_min, global_x_max), ylim = c(global_y_min, global_y_max), expand = FALSE) +
            ggplot2::theme_void() +
            ggplot2::theme(plot.background = ggplot2::element_rect(fill = pal$bg, color = NA), panel.background = ggplot2::element_rect(fill = pal$bg, color = NA), legend.position = "none")

        png_file <- file.path(temp_dir, sprintf("frame_%04d.png", i))
        png_files[i] <- png_file
        
        ggplot2::ggsave(
            filename = png_file, plot = p,
            width = max((span_x * 1.2 * scale_factor), 10), height = max((span_y * 1.2 * scale_factor), 10),
            units = "cm", bg = pal$bg
        )
        
        cli::cli_progress_update()
    }
    cli::cli_progress_done()
    
    message("\nStitching frames into GIF...")
    gifski::gifski(png_files, output_file, delay = 1/fps, width = span_x * 1.2 * scale_factor * 15, height = span_y * 1.2 * scale_factor * 15)
    message(sprintf("Done! Animation saved to: %s", output_file))
    
    # Cleanup temp directory
    unlink(temp_dir, recursive = TRUE)
    invisible(output_file)
}