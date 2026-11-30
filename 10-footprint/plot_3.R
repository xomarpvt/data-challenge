lorenz_plot <- function(lc_df) {
    
    ggplot(lc_df, aes(x = p, y = L)) +
        geom_ribbon(
            aes(ymin = L, ymax = p),
            fill = "steelblue",
            alpha = 0.15
        ) +
        geom_abline(
            slope = 1,
            intercept = 0,
            linetype = "dashed",
            colour = "grey25"
        ) +
        geom_line(
            colour = "steelblue",
            linewidth = 1.25
        ) +
        scale_x_continuous(
            breaks = seq(0, 1, by = 0.2),
            labels = percent_format(),
            limits = c(0, 1),
            expand = c(0, 0)
        ) +
        scale_y_continuous(
            breaks = seq(0, 1, by = 0.2),
            labels = percent_format(),
            limits = c(0, 1),
            expand = c(0, 0)
        ) +
        coord_equal() +
        labs(
            title = expression(
                "Lorenz curve of global CO"[2] * " emissions"
            ),
            subtitle = "2025 | The shaded area represents the inequality gap",
            x = "Cumulative share of countries",
            y = expression(
                "Cumulative share of CO"[2] * " emissions"
            )
        ) +
        theme_minimal(base_size = 12) +
        theme(
            panel.grid.minor = element_blank(),
            plot.margin = margin(10, 20, 10, 10),
            plot.title = element_text(
                face = "bold"
            ),
            plot.subtitle = element_text(
                colour = "grey40",
                size = 10
            ),
            axis.title.x = element_text(
                margin = margin(t = 10)
            ),
            axis.title.y = element_text(
                margin = margin(r = 10)
            )
        )
}