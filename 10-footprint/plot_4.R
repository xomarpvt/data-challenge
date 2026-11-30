bump_plot <- function(data, n_countries = 10) {

    latest_year <- data |>
        filter(
            !is.na(iso_code),
            !str_starts(iso_code, "OWID"),
            !is.na(co2)
        ) |>
        summarise(latest_year = max(year)) |>
        pull(latest_year)
    
    first_year <- latest_year - 9
    
    # ------------------------------------------------------------
    # Select the top 10 countries by total CO2 emissions
    # in the latest available year
    # ------------------------------------------------------------
    
    top_countries <- data |>
        filter(
            year == latest_year,
            !is.na(iso_code),
            !str_starts(iso_code, "OWID"),
            !is.na(co2),
            co2 > 0
        ) |>
        slice_max(
            order_by = co2,
            n = n_countries,
            with_ties = FALSE
        ) |>
        pull(iso_code)
    
    # ------------------------------------------------------------
    # Prepare per-capita emissions data
    # ------------------------------------------------------------
    
    plot_data <- data |>
        filter(
            iso_code %in% top_countries,
            year >= first_year,
            year <= latest_year,
            !is.na(co2_per_capita)
        )
    
    # ------------------------------------------------------------
    # Create smooth curves using natural splines
    # ------------------------------------------------------------
    
    smooth_data <- plot_data |>
        group_by(iso_code) |>
        group_modify(~ {
            
            country_data <- arrange(.x, year)
            
            if (nrow(country_data) >= 3) {
                
                curve <- stats::spline(
                    x = country_data$year,
                    y = country_data$co2_per_capita,
                    n = 200,
                    method = "natural"
                )
                
                tibble(
                    year = curve$x,
                    co2_per_capita = curve$y
                )
                
            } else if (nrow(country_data) == 2) {
                
                curve <- stats::approx(
                    x = country_data$year,
                    y = country_data$co2_per_capita,
                    n = 200
                )
                
                tibble(
                    year = curve$x,
                    co2_per_capita = curve$y
                )
                
            } else {
                
                tibble(
                    year = country_data$year,
                    co2_per_capita = country_data$co2_per_capita
                )
            }
        }) |>
        ungroup()
    
    # ------------------------------------------------------------
    # Labels for the latest year
    # ------------------------------------------------------------
    
    end_labels <- plot_data |>
        filter(year == latest_year)
    
    # ------------------------------------------------------------
    # Per-capita emissions chart
    # ------------------------------------------------------------
    ggplot(
        plot_data,
        aes(
            x = year,
            y = co2_per_capita,
            color = iso_code,
            group = iso_code
        )
    ) +
        
        # Smooth country trajectories
        geom_line(
            data = smooth_data,
            linewidth = 1.25
        ) +
        
        # Original data points
        geom_point(
            size = 3
        ) +
        
        # Country labels
        geom_text(
            data = end_labels,
            aes(
                x = year + 0.25,
                label = country
            ),
            hjust = 0,
            fontface = "bold",
            size = 3.5,
            show.legend = FALSE
        ) +
        
        scale_x_continuous(
            breaks = seq(first_year, latest_year),
            limits = c(first_year, latest_year + 1.5),
            expand = expansion(mult = c(0.01, 0))
        ) +
        
        scale_y_continuous(
            labels = label_number(accuracy = 0.1)
        ) +
        
        coord_cartesian(clip = "off") +
        
        labs(
            title = expression(
                "CO"[2] * " per capita among the top 10 total emitters"
            ),
            subtitle = paste0(
                "Top ",
                n_countries,
                " countries by total CO2 emissions in ",
                latest_year
            ),
            x = "Year",
            y = expression(
                "CO"[2] * " emissions per capita (tonnes per person)"
            ),
            color = "Country"
        ) +
        
        guides(
            color = "none"
        ) +
        
        theme_minimal(base_size = 12) +
        
        theme(
            panel.grid.minor = element_blank(),
            
            panel.grid.major.x = element_line(
                color = "grey90",
                linewidth = 0.4
            ),
            
            panel.grid.major.y = element_line(
                color = "grey88",
                linewidth = 0.5
            ),
            
            plot.title = element_text(
                face = "bold"
            ),
            
            plot.subtitle = element_text(
                color = "grey40",
                size = 10
            ),
            
            axis.title.x = element_text(
                margin = margin(t = 10)
            ),
            
            axis.title.y = element_text(
                margin = margin(r = 10)
            ),
            
            plot.margin = margin(
                t = 10,
                r = 25,
                b = 10,
                l = 10
            )
        )
}