base_plot <- function(data) {
    set.seed(123)
    
    return (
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
                        edge_width = weight,
                        edge_colour = weight
                    ),
                    alpha = 0.8,
                    lineend = "round"
                ) +
                geom_node_point(
                    size = 2,
                    colour = "#263B50"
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
                scale_edge_width_continuous(
                    range = c(0.3, 3.2),
                    trans = "sqrt",
                    guide = "none"
                ) +
                scale_edge_colour_gradientn(
                    colours = c(
                        "#DCEAF2",
                        "#8BB8CE",
                        "#397F9E",
                        "#123D59"
                    ),
                    trans = "sqrt",
                    guide = "none"
                ) +
                labs(
                    title = "European Gas Network",
                    subtitle = "Country connections weighted by cumulative gas flow",
                    caption = "Source: IEA dataset | Node positions do not represent geographical locations"
                ) +
                theme_graph(base_family = "sans") +
                    theme(
                        legend.position = "none",
                        plot.title = element_text(
                            size = 20,
                            face = "bold",
                            colour = "#183247",
                            margin = margin(b = 8)
                        ),
                        plot.subtitle = element_text(
                            size = 11,
                            colour = "#657786",
                            margin = margin(b = 18)
                        ),
                        
                        plot.caption = element_text(
                            size = 9,
                            colour = "#84929D",
                            margin = margin(t = 18)
                        ),
                        plot.background = element_rect(
                            fill = "#FAFCFE",
                            colour = NA
                        ),
                        panel.background = element_rect(
                            fill = "#FAFCFE",
                            colour = NA
                        ),
                        plot.margin = margin(25, 30, 25, 20)
                    )
    )
}