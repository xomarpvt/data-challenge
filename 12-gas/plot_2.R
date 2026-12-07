centrality_plot <- function(data, measure = c("katz", "power")) {
    measure <- match.arg(measure)
    
    meta <- list(
        katz = list(
            title    = "European Gas Network: Katz Centrality",
            subtitle = "Node size is proportional to Katz centrality (interconnection hubs); edge width to cumulative gas flow",
            label    = "Katz centrality",
            fill     = "#397F9E"
        ),
        power = list(
            title    = "European Gas Network: Power Centrality",
            subtitle = "Node size is proportional to power centrality (\u03b2 < 0); edge width to cumulative gas flow",
            label    = "Power centrality",
            fill     = "#C8553D"
        )
    )[[measure]]
    
    set.seed(123)
    
    data |>
        activate(nodes) |>
        mutate(
            country = if_else(
                country == "Macedonia. Former Yugoslav Republic",
                "Macedonia",
                country
            )
        ) |>
        ggraph(layout = "stress") +
        geom_edge_link(
            aes(
                edge_width  = weight,
                edge_colour = weight
            ),
            alpha = 0.8,
            lineend = "round"
        ) +
        geom_node_point(
            aes(size = .data[[measure]]),
            shape  = 21,
            fill   = meta$fill,
            colour = "#263B50",
            stroke = 0.6,
            alpha  = 0.9
        ) +
        geom_node_text(
            aes(label = country),
            repel = TRUE,
            size = 3.0,
            colour = "#263B50",
            fontface = "bold",
            box.padding = 0.7,
            point.padding = 0.6,
            max.overlaps = Inf
        ) +
        scale_size_continuous(
            range = c(2, 14),
            name  = meta$label
        ) +
        scale_edge_width_continuous(
            range = c(0.3, 3.2),
            trans = "sqrt",
            guide = "none"
        ) +
        scale_edge_colour_gradientn(
            colours = c("#DCEAF2", "#8BB8CE", "#397F9E", "#123D59"),
            trans = "sqrt",
            guide = "none"
        ) +
        labs(
            title    = meta$title,
            subtitle = meta$subtitle,
            caption  = "Source: IEA dataset | Node positions do not represent geographical locations"
        ) +
        theme_graph(base_family = "sans") +
        theme(
            legend.position = "right",
            legend.direction = "vertical",
            legend.title = element_text(size = 10, colour = "#657786"),
            plot.title = element_text(
                size = 20, face = "bold", colour = "#183247",
                margin = margin(b = 8)
            ),
            plot.subtitle = element_text(
                size = 11, colour = "#657786",
                margin = margin(b = 18)
            ),
            plot.caption = element_text(
                size = 9, colour = "#84929D",
                margin = margin(t = 18)
            ),
            plot.background  = element_rect(fill = "#FAFCFE", colour = NA),
            panel.background = element_rect(fill = "#FAFCFE", colour = NA),
            plot.margin = margin(25, 30, 25, 20)
        )
}