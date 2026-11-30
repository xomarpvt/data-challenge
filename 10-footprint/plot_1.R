stack_plot <- function(data) {
    
    continents <- c(
        "Africa",
        "Asia",
        "Europe",
        "North America",
        "South America",
        "Oceania"
    )
    
    return (
        data |>
            filter(
                country %in% continents,
                !is.na(co2),
                year >= 1900
            ) |>
            mutate(
                country = factor(country, levels = continents)
            ) |>
            ggplot(
                aes(
                    x = year,
                    y = co2,
                    fill = country
                )
            ) +
            geom_area(
                position = "stack",
                color = "white",
                linewidth = 0.15
            ) +
            scale_x_continuous(
                breaks = breaks_width(10),       # Labels every 10 years
                minor_breaks = breaks_width(5),  # Grid lines every 5 years
                expand = expansion(mult = c(0, 0.05))
            ) +
            scale_y_continuous(
                breaks = breaks_width(10000),       # Labels every 10,000 Mt
                minor_breaks = breaks_width(5000),  # Grid lines every 5,000 Mt
                labels = label_number(
                    big.mark = ",",
                    decimal.mark = ".",
                    suffix = " Mt"
                ),
                expand = expansion(mult = c(0, 0.05))
            ) +
            scale_fill_brewer(
                palette = "Set2",
                name = "Continent"
            ) +
            guides(
                fill = guide_legend(
                    nrow = 1,
                    byrow = TRUE
                )
            ) +
            labs(
                title = expression("Annual CO"[2] * " emissions by continent"),
                subtitle = "Territorial emissions since 1900",
                x = "Year",
                y = expression("Annual CO"[2] * " emissions")
            ) +
            theme_minimal(base_size = 12) +
            theme(
                legend.position = "bottom",
                legend.box = "horizontal",
                panel.grid.minor.x = element_line(
                    color = "grey90",
                    linewidth = 0.35
                ),
                panel.grid.major.y = element_line(
                    color = "grey85",
                    linewidth = 0.5
                ),
                panel.grid.minor.y = element_line(
                    color = "grey92",
                    linewidth = 0.35
                ),
                plot.title = element_text(face = "bold"),
                axis.title.x = element_text(
                    margin = margin(t = 12)
                ),
                axis.title.y = element_text(
                    margin = margin(r = 12)
                ),
                axis.text.x = element_text(
                    margin = margin(t = 6)
                ),
                axis.text.y = element_text(
                    margin = margin(r = 6)
                ),
                plot.margin = margin(
                    t = 10,
                    r = 50,
                    b = 10,
                    l = 10
                )
            )
    )
}