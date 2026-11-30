circular_plot <- function(data, yr, lbls) {

    # Continent colors
    continent_colors <- c(
        "Africa" = "#66C2A5",
        "Asia" = "#FC8D62",
        "Europe" = "#8DA0CB",
        "North America" = "#E78AC3",
        "South America" = "#A6D854",
        "Oceania" = "#FFD92F"
    )

    # Prepare country-level data
    countries <- data |>
        filter(
            year == yr,
            !is.na(iso_code),
            !str_starts(iso_code, "OWID"),
            !is.na(co2),
            co2 > 0
        ) |>
        mutate(
            continent_raw = countrycode(
                iso_code,
                origin = "iso3c",
                destination = "continent"
            ),
            subregion = countrycode(
                iso_code,
                origin = "iso3c",
                destination = "un.regionsub.name"
            ),
            continent = case_when(
                subregion == "South America" |
                    iso_code %in% c(
                        "ARG", "BOL", "BRA", "CHL", "COL", "ECU",
                        "FLK", "GUF", "GUY", "PRY", "PER", "SGS",
                        "SUR", "URY", "VEN"
                    ) ~ "South America",
                
                continent_raw == "Americas" ~ "North America",
                
                continent_raw %in% c(
                    "Africa",
                    "Asia",
                    "Europe",
                    "Oceania"
                ) ~ continent_raw,
                
                TRUE ~ NA_character_
            )
        ) |>
        filter(!is.na(continent)) |>
        arrange(desc(co2)) |>
        mutate(
            country_rank = row_number(),
            show_label = country_rank <= lbls,
            country_id = paste0("country_", iso_code),
            continent_id = paste0(
                "continent_",
                str_replace_all(continent, " ", "_")
            )
        )

    # Check data availability
    if (nrow(countries) == 0) {
        stop(
            paste(
                "No country-level CO2 data available for",
                yr
            )
        )
    }

    # Hierarchy: World -> continents -> countries
    edges <- bind_rows(
        countries |>
            distinct(continent_id) |>
            transmute(
                from = "world",
                to = continent_id
            ),
        countries |>
            transmute(
                from = continent_id,
                to = country_id
            )
    )

    # World node
    world_node <- tibble(
        name = "world",
        label = "World",
        node_type = "World",
        continent = NA_character_,
        emissions = 0,
        show_label = FALSE
    )
    
    # Continent nodes
    continent_nodes <- countries |>
        distinct(continent, continent_id) |>
        transmute(
            name = continent_id,
            label = continent,
            node_type = "Continent",
            continent = continent,
            emissions = 0,
            show_label = FALSE
        )
    
    # Country nodes
    country_nodes <- countries |>
        transmute(
            name = country_id,
            label = iso_code,
            node_type = "Country",
            continent = continent,
            emissions = co2,
            show_label = show_label
        )
    
    nodes <- bind_rows(
        world_node,
        continent_nodes,
        country_nodes
    )

    # Build hierarchical graph
    emissions_graph <- graph_from_data_frame(
        d = edges,
        vertices = nodes,
        directed = TRUE
    ) |>
        as_tbl_graph()

    # Circular packing chart
    ggraph(
        emissions_graph,
        layout = "circlepack",
        weight = emissions
    ) +
        
        # World background
        geom_node_circle(
            aes(filter = node_type == "World"),
            fill = "#F7F7F7",
            color = NA
        ) +
        
        # Continent areas
        geom_node_circle(
            aes(
                filter = node_type == "Continent",
                fill = continent
            ),
            alpha = 0.20,
            color = "white",
            linewidth = 1,
            show.legend = FALSE
        ) +
        
        # Country circles
        geom_node_circle(
            aes(
                filter = node_type == "Country",
                fill = continent
            ),
            alpha = 0.90,
            color = "white",
            linewidth = 0.35,
            show.legend = TRUE
        ) +
        
        # ISO labels for the largest emitting countries
        geom_node_text(
            aes(
                label = label,
                filter = node_type == "Country" & show_label
            ),
            color = "#222222",
            fontface = "bold",
            size = 3,
            lineheight = 0.9
        ) +
        
        # Outer World border
        geom_node_circle(
            aes(filter = node_type == "World"),
            fill = NA,
            color = "#444444",
            linewidth = 1
        ) +
        
        scale_fill_manual(
            values = continent_colors,
            name = "Continent"
        ) +
        
        coord_fixed(
            clip = "off",
            expand = FALSE
        ) +
        
        labs(
            title = expression(
                "Global CO"[2] * " emissions by country"
            ),
            subtitle = paste0(
                yr,
                " | Circle size represents annual emissions"
            )
        ) +
        
        guides(
            fill = guide_legend(
                nrow = 2,
                byrow = TRUE,
                override.aes = list(
                    alpha = 1,
                    color = NA
                )
            )
        ) +
        
        theme_void(base_size = 12) +
        
        theme(
            legend.position = "bottom",
            legend.direction = "horizontal",
            legend.title = element_text(
                face = "bold"
            ),
            legend.spacing.x = unit(5, "pt"),
            
            plot.title = element_text(
                face = "bold",
                size = 16,
                margin = margin(b = 5)
            ),
            plot.subtitle = element_text(
                color = "grey40",
                size = 11,
                margin = margin(b = 8)
            ),
            
            # Keep the plotting area approximately square
            aspect.ratio = 1,
            
            # Remove lateral margins
            plot.margin = margin(
                t = 10,
                r = 0,
                b = 5,
                l = 0
            )
        )
}