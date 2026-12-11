split_two <- function(x) {
    map_chr(x, \(s) {
        w <- str_split(s, "\\s+")[[1]]
        if (length(w) < 2) return(s)
        cum <- cumsum(nchar(w)) + seq_along(w) - 1  # chars up to end of each word
        k   <- min(which.min(abs(cum - nchar(s) / 2)), length(w) - 1)
        paste(paste(w[1:k], collapse = " "), paste(w[-(1:k)], collapse = " "), sep = "\n")
    })
}

circular_plot <- function(data) {
    return (
        data |>
            activate(nodes) |>
            mutate(label = split_two(discipline)) |>
            activate(edges) |>
            filter(!edge_is_loop()) |>
            filter(weight > quantile(weight, 0.90)) |>
            ggraph(layout = "circle") +
            geom_edge_arc(
                aes(edge_width = weight, edge_alpha = weight),
                strength = 0.2, colour = "#4a6fa5"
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
            scale_edge_width(range = c(0.2, 2), trans = "log10", guide = "none") +
            scale_edge_alpha(range = c(0.15, 0.7), trans = "log10", guide = "none") +
            scale_size(range = c(1.5, 7), guide = "none") +
            scale_x_continuous(expand = expansion(mult = 0.35)) +
            scale_y_continuous(expand = expansion(mult = 0.35)) +
            coord_fixed() +
            labs(
                title    = "Citation flows between scientific disciplines",
                subtitle = "Top 10% of flows (self-citations excluded). Edge width = flow, node size = number of papers",
                caption  = "Source: CWTS in-house Web of Science, 2000–2016 · Franceschet & Colavizza (2020)"
            ) +
            theme_graph(base_family = "sans") +
            theme(
                plot.title    = element_text(face = "bold", size = 14),
                plot.subtitle = element_text(colour = "grey40", size = 9),
                plot.caption  = element_text(colour = "grey50", size = 8)
            )
    )
}