circular_plot_norm <- function(data, title, subtitle, sign_filter = "both") {
    data |>
        activate(nodes) |>
        mutate(label = split_two(discipline)) |>
        activate(edges) |>
        filter(!edge_is_loop()) |>
        mutate(
            abs_weight = abs(weight),
            dev_sign   = factor(
                ifelse(weight > 0, "Above expected", "Below expected"),
                levels = c("Above expected", "Below expected")
            )
        ) |>
        filter(abs_weight > quantile(abs_weight, 0.90)) |>
        filter(
            sign_filter == "both" |
                (sign_filter == "positive" & weight > 0) |
                (sign_filter == "negative" & weight < 0)
        ) |>
        ggraph(layout = "circle") +
        geom_edge_arc(
            aes(edge_width = abs_weight, edge_alpha = abs_weight, edge_colour = dev_sign),
            strength = 0.2
        ) +
        geom_node_point(aes(size = size), colour = "#1f2d3d") +
        geom_node_text(
            aes(
                x = x * 1.10, y = y * 1.10, label = label,
                angle = {a <- atan2(y, x) * 180 / pi; ifelse(x < 0, a + 180, a)},
                hjust = ifelse(x < 0, 1, 0)
            ),
            size = 2.6, colour = "grey20", lineheight = 0.85
        ) +
        scale_edge_colour_manual(
            values = c("#4a6fa5", "#c0504d"),
            limits = c("Above expected", "Below expected"),
            drop   = FALSE,
            name   = NULL
        ) +
        scale_edge_width(range = c(0.2, 2), trans = "log10", guide = "none") +
        scale_edge_alpha(range = c(0.15, 0.7), trans = "log10", guide = "none") +
        scale_size(range = c(1.5, 7), guide = "none") +
        scale_x_continuous(expand = expansion(mult = 0.50)) +
        scale_y_continuous(expand = expansion(mult = 0.40)) +
        coord_fixed() +
        labs(title = title, subtitle = subtitle) +
        theme_graph(base_family = "sans") +
        theme(
            plot.title    = element_text(face = "bold", size = 14),
            plot.subtitle = element_text(colour = "grey40", size = 9),
            plot.margin  = margin(5, 5, 5, 5)
        )
}

combined_plot <- function(sign_filter) {
    p_x <- circular_plot_norm(
        citations_norm_x, "X-test",
        "Top 10% of deviations from expected flow (self-citations excluded).\nEdge width = |(F - E)/\u221aE|",
        sign_filter
    )
    p_g <- circular_plot_norm(
        citations_norm_g, "G-test",
        "Top 10% of deviations from expected flow (self-citations excluded).\nEdge width = |F \u00b7 log(F/E)|",
        sign_filter
    )
    p_x + p_g +
        plot_layout(ncol = 2, widths = c(1, 1), guides = "collect") +
        plot_annotation(
            title   = "Normalized citation flows between scientific disciplines",
            caption = "Source: CWTS in-house Web of Science, 2000\u20132016 \u00b7 Franceschet & Colavizza (2020)",
            theme   = theme(
                plot.title   = element_text(face = "bold", size = 16),
                plot.caption = element_text(colour = "grey50", size = 8),
                plot.margin  = margin(15, 15, 15, 15)
            )
        ) &
        theme(legend.position = "bottom")
}