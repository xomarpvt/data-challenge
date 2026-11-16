# ------------------------------------------------------------
# Circular barplot of temperature anomalies (data art)
# ------------------------------------------------------------

base_artwork <- function(temp) {
    
    library(tidyverse)
    library(scales)
    
    
    # 1. DATA --------------------------------------------------------------
    
    df <- temp
    
    # `df` = your dataset with the following columns:
    # Year, month, anomaly, date
    # df <- read_csv("your_file.csv")
    
    annual <- df |>
        group_by(Year) |>
        summarise(
            anomaly = mean(anomaly, na.rm = TRUE),
            .groups = "drop"
        ) |>
        arrange(Year)
    
    N <- nrow(annual)
    
    
    # 2. PARAMETERS (this is where you experiment and iterate) -------------
    
    dir         <- 1      #  1 = clockwise (starts at 12 o'clock, ends at 9 o'clock)
    # -1 = counterclockwise (mirrors the entire plot)
    span_deg    <- 270    # Angular span occupied by the bars
    r0          <- 1.2    # Radius of the "zero" reference ring
    k           <- 1      # Bar length per degree of temperature anomaly
    bar_w       <- 0.8    # Bar width (fraction of the angular slot)
    label_every <- 1      # Display one year label every N bars
    label_size  <- 1.5
    bg          <- "#0d1117"
    
    
    # 3. GEOMETRY ---------------------------------------------------------
    
    span  <- span_deg * pi / 180
    dphi  <- span / N                       # Angular slot allocated to each year
    phi_c <- (seq_len(N) - 0.5) * dphi      # Center of each bar
    
    # Angle phi: 0 = 12 o'clock, increasing in the selected direction.
    
    to_x <- function(phi, r) dir * r * sin(phi)
    to_y <- function(phi, r) r * cos(phi)
    
    
    # Bars as annular sectors ----------------------------------------------
    
    make_bar <- function(i) {
        
        a <- (i - 1) * dphi + dphi * (1 - bar_w) / 2
        b <- a + dphi * bar_w
        p <- seq(a, b, length.out = 6)
        
        r_end <- r0 + annual$anomaly[i] * k
        
        tibble(
            phi = c(p, rev(p)),
            r   = c(rep(r0, 6), rep(r_end, 6)),
            id  = i,
            anomaly = annual$anomaly[i]
        )
    }
    
    bars <- map_dfr(seq_len(N), make_bar) |>
        mutate(
            x = to_x(phi, r),
            y = to_y(phi, r)
        )
    
    
    # Year labels ----------------------------------------------------------
    
    # Year labels, positioned just outside the tip of each bar.
    
    labs <- annual |>
        mutate(
            id  = row_number(),
            phi = phi_c,
            r   = pmax(r0, r0 + anomaly * k) + 0.05,
            x   = to_x(phi, r),
            y   = to_y(phi, r)
        ) |>
        filter((id - 1) %% label_every == 0) |>
        mutate(
            ang   = atan2(y, x) * 180 / pi,
            flip  = x < 0,
            angle = if_else(flip, ang + 180, ang),
            hjust = if_else(flip, 1, 0)
        )
    
    
    # Zero-level arrow -----------------------------------------------------
    
    # Zero-level arrow, colored through linear interpolation of the data.
    
    n_line   <- 500
    phi_line <- seq(0, span + 3 * dphi, length.out = n_line)
    
    arrow_df <- tibble(
        phi = phi_line,
        anomaly = approx(
            phi_c,
            annual$anomaly,
            xout = phi_line,
            rule = 2
        )$y,
        x = to_x(phi_line, r0),
        y = to_y(phi_line, r0)
    )
    
    # The arrowhead is defined by the final segment of the circular path.
    
    head_df <- tibble(
        x = arrow_df$x[n_line - 4],
        y = arrow_df$y[n_line - 4],
        xend = arrow_df$x[n_line],
        yend = arrow_df$y[n_line],
        anomaly = arrow_df$anomaly[n_line]
    )
    
    
    # 4. COLD-TO-WARM COLOR PALETTE ---------------------------------------
    
    lo <- min(annual$anomaly)
    hi <- max(annual$anomaly)
    
    pal_cols <- c(
        "#1d3b8b",
        "#5aa9e6",
        "#f4efe6",
        "#f6a05b",
        "#e63946",
        "#7a0019"
    )
    
    pal_vals <- rescale(
        c(lo, lo / 2, 0, hi / 3, 2 * hi / 3, hi),
        from = c(lo, hi)
    )
    
    
    # 5. TEXT IN THE EMPTY QUADRANT ---------------------------------------
    
    R_max <- r0 + hi * k + 0.3
    
    tx <- -dir * R_max * 0.55
    ty <-  R_max * 0.55
    
    titolo <- "Provisional title"
    
    descr <- str_wrap(
        paste0(
            "Each bar represents one year, from ",
            min(annual$Year),
            " to ",
            max(annual$Year),
            ". Positive anomalies extend outward, while negative ",
            "anomalies extend inward relative to the reference mean. ",
            "Data: NASA GISS."
        ),
        width = 38
    )
    
    
    # 6. PLOT --------------------------------------------------------------
    
    p <- ggplot() +
        
        # Annual anomaly bars.
        geom_polygon(
            data = bars,
            aes(x, y, group = id, fill = anomaly),
            colour = NA
        ) +
        
        # Dark halo underneath the arrow, followed by the colored arrow.
        geom_path(
            data = arrow_df,
            aes(x, y),
            colour = bg,
            linewidth = 2.6,
            lineend = "round"
        ) +
        
        geom_path(
            data = arrow_df,
            aes(x, y, colour = anomaly),
            linewidth = 1.3,
            lineend = "round"
        ) +
        
        # Arrowhead at the end of the circular path.
        geom_segment(
            data = head_df,
            aes(
                x = x,
                y = y,
                xend = xend,
                yend = yend,
                colour = anomaly
            ),
            linewidth = 1.3,
            arrow = arrow(
                length = unit(0.22, "cm"),
                type = "closed"
            )
        ) +
        
        # Year labels.
        geom_text(
            data = labs,
            aes(
                x,
                y,
                label = Year,
                angle = angle,
                hjust = hjust
            ),
            colour = "grey80",
            size = label_size,
            vjust = 0.5
        ) +
        
        # Provisional title in the empty quadrant.
        annotate(
            "text",
            x = tx,
            y = ty + 0.45,
            label = titolo,
            colour = "white",
            size = 7,
            fontface = "bold"
        ) +
        
        # Automatic description of the visualization.
        annotate(
            "text",
            x = tx,
            y = ty - 0.15,
            label = descr,
            colour = "grey75",
            size = 3.2,
            lineheight = 1.1
        ) +
        
        # Shared cold-to-warm color scales for bars and arrow.
        scale_fill_gradientn(
            colours = pal_cols,
            values = pal_vals,
            limits = c(lo, hi),
            guide = "none"
        ) +
        
        scale_colour_gradientn(
            colours = pal_cols,
            values = pal_vals,
            limits = c(lo, hi),
            guide = "none"
        ) +
        
        # Fixed square plotting area.
        coord_fixed(
            xlim = c(-R_max, R_max),
            ylim = c(-R_max, R_max),
            clip = "off"
        ) +
        
        theme_void() +
        
        theme(
            plot.background = element_rect(
                fill = bg,
                colour = NA
            ),
            panel.background = element_rect(
                fill = bg,
                colour = NA
            ),
            plot.margin = margin(20, 20, 20, 20)
        )
    
    # print(p)
    
    # 7. EXPORT ------------------------------------------------------------

    ggsave(
        "base_artwork.svg",
        p,
        width = 12,
        height = 12,
        bg = bg
    )
}
