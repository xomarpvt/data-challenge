# ============================================================
# CIRCULAR BARPLOT OF TEMPERATURE ANOMALIES — DATA ART
# ============================================================
# A circular visualization of annual global temperature
# anomalies, featuring:
#   - Radial bars colored by temperature anomaly
#   - A continuous trend-colored arrow along the zero baseline
#   - Reference rings at regular temperature intervals
#   - Decade markers and enlarged year labels
#   - A seven-segment LED-style central temperature display
#   - Automatically fitted title and subtitle
#
# All visual components are permanently enabled.
# Parameters are grouped by visual component so that each
# section contains everything needed to customize that element.
# ============================================================


square_artwork <- function(temp) {
    
    # 1. LIBRARIES ------------------------------------------------
    
    library(tidyverse)
    library(scales)
    
    
    # 2. DATA PREPARATION -----------------------------------------
    
    # `temp` is the input dataset and must contain:
    #   Year     : calendar year
    #   month    : month (not directly used in this annual plot)
    #   anomaly  : temperature anomaly in degrees Celsius
    #   date     : date (not directly used in this annual plot)
    
    df <- temp
    
    # Aggregate monthly observations into annual mean anomalies.
    # Missing values are ignored when calculating yearly means.
    
    annual <- df |>
        group_by(Year) |>
        summarise(
            anomaly = mean(anomaly, na.rm = TRUE),
            .groups = "drop"
        ) |>
        arrange(Year)
    
    N <- nrow(annual)
    
    
    # 3. GENERAL GEOMETRY -----------------------------------------
    
    # Angular span occupied by the circular barplot.
    # The remaining 90 degrees form the open quadrant used for
    # the title and subtitle.
    
    dir      <- 1       # 1 = clockwise | -1 = mirrored counterclockwise
    span_deg <- 270
    
    span  <- span_deg * pi / 180
    dphi  <- span / N
    
    # Each annual observation occupies one angular position.
    # Bars are centered within their respective angular sectors.
    
    phi_c <- (seq_len(N) - 0.5) * dphi
    
    # Radial coordinate transformations.
    # The direction parameter mirrors the plot horizontally
    # without changing its underlying geometry.
    
    to_x <- function(phi, r) dir * r * sin(phi)
    to_y <- function(phi, r) r * cos(phi)
    
    
    # 4. BAR GEOMETRY AND APPEARANCE ------------------------------
    
    r0    <- 0.95    # Radius of the zero-anomaly reference circle
    k     <- 1       # Radial bar length per degree Celsius
    bar_w <- 0.8     # Bar width as a fraction of each angular sector
    
    # Build the polygon representing a single annual bar.
    # Positive anomalies extend outward from the zero circle;
    # negative anomalies extend inward.
    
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
    
    # Generate all annual bar polygons and convert polar coordinates
    # into Cartesian coordinates for ggplot.
    
    bars <- map_dfr(seq_len(N), make_bar) |>
        mutate(
            x = to_x(phi, r),
            y = to_y(phi, r)
        )
    
    
    # 5. COLOR PALETTE --------------------------------------------
    
    # Diverging cold-to-warm palette:
    #   Dark blue   = strong negative anomalies
    #   Light blue  = moderate negative anomalies
    #   Off-white   = values around zero
    #   Orange      = moderate positive anomalies
    #   Red         = strong positive anomalies
    #   Dark red    = highest positive anomalies
    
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
    
    # Anchor the palette at selected values across the observed range.
    # Rescaling ensures that the gradient follows the actual data range.
    
    pal_vals <- rescale(
        c(lo, lo / 2, 0, hi / 3, 2 * hi / 3, hi),
        from = c(lo, hi)
    )
    
    
    # 6. REFERENCE RINGS ------------------------------------------
    
    ring_step   <- 0.5       # Temperature interval between consecutive rings
    ring_extent <- "local"   # "local" = partial rings | "full" = complete circles
    ring_lead   <- 0.3       # Additional range used to determine local ring extent
    
    # Generate reference rings at regular anomaly intervals.
    # The zero ring is excluded because it is already represented
    # by the central baseline and the trend-colored arrow.
    
    ring_vals <- setdiff(
        seq(
            floor(lo / ring_step) * ring_step,
            ceiling(hi / ring_step) * ring_step,
            by = ring_step
        ),
        0
    )
    
    ring_vals <- ring_vals[
        abs(ring_vals) > 1e-9 &
            ring_vals >= lo - 0.1 &
            ring_vals <= hi + 0.1
    ]
    
    # Construct an individual reference ring.
    # In local mode:
    #   - Positive rings begin at the first year reaching the threshold
    #     and continue to the end of the series.
    #   - Negative rings extend from the beginning of the series
    #     to the last year reaching the threshold.
    
    make_ring <- function(v) {
        
        if (ring_extent == "full") {
            
            i1 <- 1
            i2 <- N
            
        } else {
            
            idx <- if (v > 0) {
                which(annual$anomaly >= v - ring_lead)
            } else {
                which(annual$anomaly <= v + ring_lead)
            }
            
            if (length(idx) == 0) return(NULL)
            
            i1 <- if (v > 0) min(idx) else 1
            i2 <- if (v > 0) N else max(idx)
        }
        
        phi <- seq(
            (i1 - 1) * dphi,
            i2 * dphi,
            length.out = 150
        )
        
        tibble(
            ring = v,
            i1 = i1,
            i2 = i2,
            phi = phi,
            x = to_x(phi, r0 + v * k),
            y = to_y(phi, r0 + v * k)
        )
    }
    
    ring_df <- map_dfr(ring_vals, make_ring)
    
    # Place each ring label at its endpoint.
    # Positive labels appear at the end of the corresponding arc;
    # negative labels appear at its beginning.
    
    ring_lab <- ring_df |>
        group_by(ring) |>
        summarise(
            i1 = first(i1),
            i2 = first(i2),
            .groups = "drop"
        ) |>
        mutate(
            phi = if_else(
                ring > 0,
                i2 * dphi + 0.03,
                (i1 - 1) * dphi - 0.03
            ),
            r = r0 + ring * k,
            x = to_x(phi, r),
            y = to_y(phi, r),
            hjust = if_else(
                ring > 0,
                if (dir == 1) 0 else 1,
                if (dir == 1) 1 else 0
            ),
            label = gsub(
                "-",
                "\u2212",
                sprintf("%+.1f\u00b0C", ring)
            )
        )
    
    
    # 7. DECADE MARKERS -------------------------------------------
    
    # Highlight years ending in zero with:
    #   - A radial tick extending beyond the corresponding bar
    #   - A larger year label
    #
    # These years are excluded from the standard labels later
    # to prevent duplicate annotations.
    
    d <- annual |>
        mutate(
            phi = phi_c,
            tip = pmax(r0, r0 + anomaly * k)
        ) |>
        filter(Year %% 10 == 0)
    
    # Tick marks extend slightly inward and outward from each bar tip.
    
    tick <- tibble(
        x = to_x(d$phi, r0 - 0.12),
        y = to_y(d$phi, r0 - 0.12),
        xend = to_x(d$phi, d$tip + 0.12),
        yend = to_y(d$phi, d$tip + 0.12)
    )
    
    
    # 8. RADIAL TEXT POSITIONING ----------------------------------
    
    # Convert polar positions into Cartesian coordinates and calculate
    # the rotation and horizontal justification of radial labels.
    #
    # Labels on the left half of the plot are flipped by 180 degrees
    # so that text remains readable on both sides of the circle.
    
    radial_df <- function(phi, r, outward = TRUE) {
        
        x <- to_x(phi, r)
        y <- to_y(phi, r)
        
        ang  <- atan2(y, x) * 180 / pi
        flip <- x < 0
        
        tibble(
            x = x,
            y = y,
            angle = if_else(flip, ang + 180, ang),
            hjust = case_when(
                outward & !flip  ~ 0,
                outward & flip   ~ 1,
                !outward & !flip ~ 1,
                TRUE             ~ 0
            )
        )
    }
    
    # Decade labels are positioned slightly beyond the bar tips.
    
    decade_lab <- bind_cols(
        select(d, Year),
        radial_df(d$phi, d$tip + 0.17)
    )
    
    decade_lab_end <- radial_df(
        d$phi,
        d$tip + 0.17 + 0.2
    )
    
    
    # 9. CENTRAL TEMPERATURE CHANGE DISPLAY ----------------------
    
    # The central display compares:
    #
    #   Mean anomaly of the last N years
    #   MINUS
    #   Mean anomaly of a reference period or the first N years.
    #
    # delta_ref = c(start_year, end_year):
    #   Compare against the specified reference period.
    #
    # delta_ref = NULL:
    #   Compare against the first delta_first_n years.
    #
    # Examples:
    #   baseline vs last 5 years:
    #     delta_ref <- c(1951, 1980)
    #     delta_last_n <- 5
    #
    #   First vs last decade:
    #     delta_ref <- NULL
    #     delta_first_n <- 10
    #     delta_last_n <- 10
    
    baseline      <- c(1951, 1980)  # Reference period shown in the subtitle
    delta_ref     <- baseline      # Comparison period; NULL uses the first years
    delta_first_n <- 10             # Number of initial years if delta_ref is NULL
    delta_last_n  <- 10             # Number of final years used in the comparison
    
    # Central display appearance.
    
    center_width      <- 0.80       # Display width in plot coordinate units
    center_y          <- 0.06       # Vertical position of the display
    center_shear      <- 0.14       # Horizontal shear; 0 produces upright characters
    center_col        <- "#ff5148"  # Fixed display color; NULL uses the anomaly palette
    center_lighten    <- 0.22       # Palette color lightening when center_col is NULL
    center_ghost      <- TRUE       # Show faint inactive LCD segments
    center_glow       <- 1          # Glow intensity: 0 = off, 1 = normal, 2 = strong
    center_small_size <- 2.6        # Font size of the period-comparison label
    
    # Select the reference years and the final years.
    
    ref_y <- if (is.null(delta_ref)) {
        head(annual, delta_first_n)
    } else {
        filter(
            annual,
            Year >= delta_ref[1],
            Year <= delta_ref[2]
        )
    }
    
    last_y <- tail(annual, delta_last_n)
    
    # Calculate the difference between the two period means.
    
    delta <- mean(last_y$anomaly) - mean(ref_y$anomaly)
    
    # Determine the display color.
    # If center_col is NULL, the color is derived from the same
    # cold-to-warm palette used by the annual bars.
    
    if (is.null(center_col)) {
        
        col0 <- scales::gradient_n_pal(pal_cols, pal_vals)(
            rescale(
                pmin(pmax(delta, lo), hi),
                from = c(lo, hi)
            )
        )
        
        delta_col <- colorRampPalette(c(col0, "white"))(101)[
            round(center_lighten * 100) + 1
        ]
        
    } else {
        
        delta_col <- center_col
    }
    
    
    # 9a. Seven-segment character geometry ------------------------
    
    # Each character is constructed from seven polygonal segments,
    # reproducing the appearance of a digital LED/LCD display.
    
    W   <- 0.9
    H   <- 1.7
    t   <- 0.23
    sp  <- 0.26
    gap <- 0.045
    
    ht <- t / 2
    
    seg_poly <- function(W, H, t) {
        
        ht <- t / 2
        
        xl <- ht
        xr <- W - ht
        yb <- ht
        yt <- H - ht
        ym <- H / 2
        
        hseg <- function(xs, xe, yc) {
            tibble(
                x = c(xs, xs + ht, xe - ht, xe, xe - ht, xs + ht),
                y = c(yc, yc + ht, yc + ht, yc, yc - ht, yc - ht)
            )
        }
        
        vseg <- function(xc, ys, ye) {
            tibble(
                x = c(xc, xc + ht, xc + ht, xc, xc - ht, xc - ht),
                y = c(ys, ys + ht, ye - ht, ye, ye - ht, ys + ht)
            )
        }
        
        list(
            a = hseg(xl + gap, xr - gap, yt),
            b = vseg(xr, ym + gap, yt - gap),
            c = vseg(xr, yb + gap, ym - gap),
            d = hseg(xl + gap, xr - gap, yb),
            e = vseg(xl, yb + gap, ym - gap),
            f = vseg(xl, ym + gap, yt - gap),
            g = hseg(xl + gap, xr - gap, ym)
        )
    }
    
    # Mapping between characters and their active segments.
    # The minus sign and C are also supported.
    
    seg_map <- c(
        `0` = "abcdef",
        `1` = "bc",
        `2` = "abdeg",
        `3` = "abcdg",
        `4` = "bcfg",
        `5` = "acdfg",
        `6` = "acdefg",
        `7` = "abc",
        `8` = "abcdefg",
        `9` = "abcdfg",
        `-` = "g",
        `C` = "adef"
    )
    
    # Build the polygon geometry for a single character.
    
    make_glyph <- function(ch) {
        
        s <- seg_poly(W, H, t)
        
        if (ch %in% names(seg_map)) {
            
            segs <- strsplit(seg_map[[ch]], "")[[1]]
            
            list(
                w = W,
                polys = s[segs],
                ghost = if (grepl("[0-9]", ch)) s else NULL
            )
            
        } else if (ch == "+") {
            
            half <- 0.5 * (W - 2 * gap)
            ym <- H / 2
            
            hbar <- tibble(
                x = W / 2 + c(-half, -half + ht, half - ht, half, half - ht, -half + ht),
                y = ym + c(0, ht, ht, 0, -ht, -ht)
            )
            
            vbar <- tibble(
                x = W / 2 + c(0, ht, ht, 0, -ht, -ht),
                y = ym + c(-half, -half + ht, half - ht, half, half - ht, -half + ht)
            )
            
            list(
                w = W,
                polys = list(h = hbar, v = vbar),
                ghost = NULL
            )
            
        } else if (ch == ".") {
            
            wd <- t * 1.15
            
            list(
                w = wd,
                polys = list(
                    p = tibble(
                        x = c(0, wd, wd, 0),
                        y = c(0, 0, wd, wd)
                    )
                ),
                ghost = NULL
            )
            
        } else {
            
            # Degree symbol: a small square-like glyph.
            
            Wd <- W * 0.6
            Hd <- H * 0.5
            td <- t * 0.8
            
            s2 <- seg_poly(Wd, Hd, td)[c("a", "b", "f", "g")]
            
            s2 <- map(
                s2,
                ~ mutate(.x, y = y + (H - Hd))
            )
            
            list(
                w = Wd,
                polys = s2,
                ghost = NULL
            )
        }
    }
    
    
    # 9b. Assemble and position the display -----------------------
    
    # Format the temperature difference with an explicit sign,
    # two decimal places and a degree-Celsius suffix.
    
    txt   <- paste0(sprintf("%+.2f", delta), "~C")
    chars <- strsplit(txt, "")[[1]]
    
    x0    <- 0
    on_l  <- list()
    off_l <- list()
    
    # Place the characters side by side, collecting active and
    # inactive segment polygons separately.
    
    for (i in seq_along(chars)) {
        
        g <- make_glyph(chars[i])
        
        for (nm in names(g$polys)) {
            on_l[[length(on_l) + 1]] <- mutate(
                g$polys[[nm]],
                x = x + x0,
                id = paste(i, nm)
            )
        }
        
        for (nm in names(g$ghost)) {
            off_l[[length(off_l) + 1]] <- mutate(
                g$ghost[[nm]],
                x = x + x0,
                id = paste(i, nm)
            )
        }
        
        x0 <- x0 + g$w + sp
    }
    
    on  <- bind_rows(on_l)
    off <- bind_rows(off_l)
    
    # Apply the horizontal shear, then center and scale the complete
    # display to the requested width and vertical position.
    
    slant <- function(d) {
        mutate(d, x = x + center_shear * y)
    }
    
    on <- slant(on)
    
    if (nrow(off) > 0) {
        off <- slant(off)
    }
    
    xr <- range(on$x)
    xm <- mean(xr)
    sc <- center_width / diff(xr)
    
    place <- function(d) {
        mutate(
            d,
            x = (x - xm) * sc,
            y = (y - H / 2) * sc + center_y
        )
    }
    
    on <- place(on)
    
    if (nrow(off) > 0) {
        off <- place(off)
    }
    
    # Label identifying the periods used in the comparison.
    
    lab_txt <- paste0(
        "Avg. ",
        min(ref_y$Year),
        "\u2013",
        max(ref_y$Year),
        " \u2192 ",
        min(last_y$Year),
        "\u2013",
        max(last_y$Year)
    )
    
    y_lab <- center_y - (H / 2) * sc - 0.09
    
    
    # 9c. Display rendering layers --------------------------------
    
    # Build the display layers in the original rendering order:
    # inactive segments, glow, active segments and period label.
    
    center_layers <- list()
    
    # Faint inactive segments create the LCD ghost effect.
    
    if (center_ghost && nrow(off) > 0) {
        
        center_layers <- c(
            center_layers,
            list(
                geom_polygon(
                    data = off,
                    aes(x, y, group = id),
                    fill = delta_col,
                    colour = NA,
                    alpha = 0.08
                )
            )
        )
    }
    
    # Multi-layer glow creates a soft LED-like luminous effect.
    # Wider outlines are more transparent; inner outlines are brighter.
    
    if (center_glow > 0) {
        
        glow_lw <- c(5.0, 3.2, 1.8, 0.8)
        
        glow_al <- pmin(
            c(0.05, 0.08, 0.13, 0.22) * center_glow,
            1
        )
        
        for (j in seq_along(glow_lw)) {
            
            center_layers <- c(
                center_layers,
                list(
                    geom_polygon(
                        data = on,
                        aes(x, y, group = id),
                        fill = NA,
                        colour = scales::alpha(delta_col, glow_al[j]),
                        linewidth = glow_lw[j],
                        linejoin = "round"
                    )
                )
            )
        }
    }
    
    # Solid active segments are rendered above the glow.
    
    center_layers <- c(
        center_layers,
        list(
            geom_polygon(
                data = on,
                aes(x, y, group = id),
                fill = delta_col,
                colour = NA
            ),
            
            geom_text(
                data = tibble(
                    x = 0,
                    y = y_lab,
                    label = lab_txt
                ),
                aes(x, y, label = label),
                colour = "#6b7280",
                alpha = 0.85,
                fontface = "bold",
                size = center_small_size,
                vjust = 1
            )
        )
    )
    
    
    # 10. TREND ARROW ---------------------------------------------
    
    # Smooth the annual anomalies using LOESS.
    # The resulting trend determines the color along the arrow,
    # while the arrow itself follows the zero-anomaly circle.
    
    trend_span <- 0.3
    
    annual$trend <- predict(
        loess(anomaly ~ Year, data = annual, span = trend_span)
    )
    
    # Arrow appearance.
    
    arrow_lw         <- 2.5   # Main arrow line thickness
    arrow_halo_extra <- 1.5   # Additional thickness of the dark halo
    head_len_cm      <- 0.5   # Arrowhead length in centimeters
    head_angle       <- 30    # Arrowhead opening angle in degrees
    head_lw          <- 2.5   # Arrowhead stroke thickness
    
    # Sample the circular path at high resolution for a smooth curve.
    # The additional 3 angular sectors allow the arrow to extend
    # slightly beyond the final bar position.
    
    n_line   <- 500
    
    phi_line <- seq(
        0,
        span + 3 * dphi,
        length.out = n_line
    )
    
    arrow_df <- tibble(
        phi = phi_line,
        trend = approx(
            phi_c,
            annual$trend,
            xout = phi_line,
            rule = 2
        )$y,
        x = to_x(phi_line, r0),
        y = to_y(phi_line, r0)
    )
    
    # The arrowhead is defined by the final segment of the path.
    # Its direction is therefore aligned with the circular trajectory.
    
    head_df <- tibble(
        x = arrow_df$x[n_line - 10],
        y = arrow_df$y[n_line - 10],
        xend = arrow_df$x[n_line],
        yend = arrow_df$y[n_line],
        trend = arrow_df$trend[n_line]
    )
    
    
    # 11. STANDARD YEAR LABELS ------------------------------------
    
    # Standard year labels are positioned just beyond the outer edge
    # of each bar.
    #
    # label_mode:
    #   "above" = all labels are placed outside the bar tips.
    #   "split" = negative labels are placed just outside the zero ring,
    #             positive labels just inside the zero ring.
    #
    # Decade years are excluded because they already have larger labels.
    
    label_every <- 1       # Display one label every N years
    label_size  <- 1.5     # Standard year label size
    label_mode  <- "above" # "above" or "split"
    label_off   <- 0.05    # Radial distance between bar and label
    
    txt_col  <- "#30343b"
    txt_face <- "bold"
    
    labs <- annual |>
        mutate(
            id = row_number(),
            phi = phi_c,
            
            outward = if (label_mode == "split") {
                anomaly < 0
            } else {
                rep(TRUE, n())
            },
            
            r = if (label_mode == "split") {
                if_else(
                    anomaly < 0,
                    r0 + label_off,
                    r0 - label_off
                )
            } else {
                pmax(r0, r0 + anomaly * k) + label_off
            }
        )
    
    labs <- bind_cols(
        labs,
        radial_df(labs$phi, labs$r, labs$outward)
    ) |>
        filter(
            (id - 1) %% label_every == 0,
            !(Year %in% d$Year)
        )
    
    
    # 12. FIGURE LIMITS AND MARGINS -------------------------------
    
    # Include all graphical elements when calculating plot limits.
    # This prevents labels, reference rings and the central display
    # from being clipped.
    
    pad_x <- 0.125  # Horizontal padding
    pad_y <- 0.030  # Vertical padding
    
    extra <- bind_rows(
        select(ring_df, x, y),
        select(ring_lab, x, y),
        select(tick, x, y),
        select(decade_lab_end, x, y),
        select(on, x, y)
    )
    
    xlim <- range(
        c(bars$x, labs$x, arrow_df$x, extra$x)
    ) + c(-pad_x, pad_x)
    
    ylim <- range(
        c(bars$y, labs$y, arrow_df$y, extra$y)
    ) + c(-pad_y, pad_y)
    
    # Extend the vertical limits equally to produce a square figure.
    # The horizontal limits remain unchanged.
    y_mid <- mean(ylim)
    y_half <- diff(xlim) / 2
    ylim <- y_mid + c(-y_half, y_half)
    
    
    # 13. TITLE AND SUBTITLE --------------------------------------
    
    # The title and subtitle occupy the open quadrant of the circular
    # plot. Their font sizes are calculated automatically from the
    # available width and height.
    #
    # The position and relative proportions can be adjusted below.
    
    title_lines <- c(
        "Are We",
        "Out of Time?"
    )
    
    title_scale <- 1.0    # 1 = maximum fitted size; >1 enlarges; <1 reduces
    title_x_gap <- 0.35   # Horizontal gap from the vertical axis
    title_y_low <- 0.30   # Lower boundary of the title/subtitle area
    title_edge  <- 0.15   # Distance from the left and top plot edges
    title_share <- 0.68   # Fraction of available height reserved for the title
    
    sub_gap_title <- 2.5  # Spacing between title and first subtitle line
    sub_gap_lines <- 2.0  # Spacing between the two subtitle lines
    sub_ratio     <- 0.30 # Maximum subtitle/title font-size ratio
    
    sub2_col <- "#6b7280"
    
    # Subtitle content is generated automatically from the dataset
    # and the selected reference period.
    
    sub_lines <- c(
        paste0(
            min(annual$Year),
            "\u2013",
            max(annual$Year),
            ": ",
            max(annual$Year) - min(annual$Year),
            " years of global temperature anomalies."
        ),
        
        paste0(
            "NASA GISTEMP v4 \u00b7 Annual data \u00b7 Reference period: ",
            baseline[1],
            "\u2013",
            baseline[2]
        )
    )
    
    # Measure text width in inches using grid graphics.
    # This allows the title and subtitle to be fitted to the plot
    # dimensions rather than relying on fixed font sizes.
    
    txt_w_in <- function(label, pt, face = txt_face) {
        
        g <- grid::textGrob(
            label,
            gp = grid::gpar(
                fontsize = pt,
                fontface = face
            )
        )
        
        grid::convertWidth(
            grid::grobWidth(g),
            "in",
            valueOnly = TRUE
        )
    }
    
    # Convert plot-coordinate distances into physical figure dimensions.
    
    fig_width  <- 12
    
    in_per_unit <- fig_width / diff(xlim)
    
    # The title box is positioned in the open quadrant.
    # Its horizontal orientation depends on the plot direction.
    
    box_x <- if (dir == 1) {
        c(xlim[1] + title_edge, -title_x_gap)
    } else {
        c(title_x_gap, xlim[2] - title_edge)
    }
    
    box_w   <- abs(diff(box_x))
    box_top <- ylim[2] - title_edge - 0.45
    box_h   <- box_top - title_y_low
    
    # Calculate the largest title font size that fits both:
    #   - The available horizontal width
    #   - The available vertical height
    
    pt_t_w <- 100 * box_w * in_per_unit /
        max(map_dbl(title_lines, txt_w_in, pt = 100))
    
    pt_t_h <- (
        title_share * box_h * in_per_unit * 72
    ) / (
        length(title_lines) * 0.95
    )
    
    title_pt <- title_scale * min(pt_t_w, pt_t_h)
    
    # The subtitle fills the available width without exceeding
    # the specified fraction of the title font size.
    
    pt_s_w <- 100 * box_w * in_per_unit /
        max(map_dbl(sub_lines, txt_w_in, pt = 100))
    
    sub_pt <- min(
        pt_s_w,
        sub_ratio * title_pt
    )
    
    # Convert font sizes from points into plot-coordinate units
    # to determine the vertical positions of the subtitle lines.
    
    pt_to_units <- function(pt) {
        pt / 72 / in_per_unit
    }
    
    h_title <- length(title_lines) * 0.9 * pt_to_units(title_pt)
    
    sub_y1 <- box_top -
        h_title -
        sub_gap_title * pt_to_units(sub_pt)
    
    sub_y2 <- sub_y1 -
        sub_gap_lines * pt_to_units(sub_pt)
    
    
    # 14. PLOT ASSEMBLY -------------------------------------------
    
    # Rendering order is important:
    #   1. Reference rings underneath the bars
    #   2. Annual anomaly bars
    #   3. Trend arrow and its dark halo
    #   4. Standard year labels
    #   5. Decade markers and labels
    #   6. Central seven-segment display
    #   7. Title and subtitle
    
    p <- ggplot() +
        
        # Reference rings and their labels.
        geom_path(
            data = ring_df,
            aes(x, y, group = ring),
            colour = txt_col,
            alpha = 0.14,
            linewidth = 0.25
        ) +
        
        geom_text(
            data = filter(ring_lab, abs(abs(ring) - 0.5) > 1e-9),
            aes(x, y, label = label, hjust = hjust),
            colour = txt_col,
            alpha = 0.45,
            size = 2.2,
            fontface = txt_face,
            vjust = 0.5
        ) +
        geom_text(
            data = filter(ring_lab, abs(abs(ring) - 0.5) <= 1e-9),
            aes(x, y, label = label, hjust = hjust),
            colour = "#555b64",
            alpha = 0.65,
            size = 2.2,
            fontface = txt_face,
            vjust = 0.5
        ) +
        
        # Annual anomaly bars.
        geom_polygon(
            data = bars,
            aes(x, y, group = id, fill = anomaly),
            colour = NA
        ) +
        
        # Dark halo underneath the trend arrow.
        geom_path(
            data = arrow_df,
            aes(x, y),
            colour = "white",
            linewidth = arrow_lw + arrow_halo_extra,
            lineend = "round"
        ) +
        
        # Trend-colored zero-baseline arrow.
        geom_path(
            data = arrow_df,
            aes(x, y, colour = trend),
            linewidth = arrow_lw,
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
                colour = trend
            ),
            linewidth = head_lw,
            arrow = arrow(
                length = unit(head_len_cm, "cm"),
                angle = head_angle,
                type = "closed"
            )
        ) +
        
        # Standard annual labels.
        geom_text(
            data = labs,
            aes(x, y, label = Year, angle = angle, hjust = hjust),
            colour = txt_col,
            fontface = txt_face,
            size = label_size,
            vjust = 0.5
        ) +
        
        # Decade ticks.
        geom_segment(
            data = tick,
            aes(
                x = x,
                y = y,
                xend = xend,
                yend = yend
            ),
            colour = txt_col,
            alpha = 0.5,
            linewidth = 0.25
        ) +
        
        # Enlarged decade labels.
        geom_text(
            data = decade_lab,
            aes(
                x,
                y,
                label = Year,
                angle = angle,
                hjust = hjust
            ),
            colour = txt_col,
            fontface = "bold",
            size = 2.8,
            vjust = 0.5
        ) +
        
        # Central display: inactive segments, glow, active segments
        # and period-comparison label.
        center_layers +
        
        # Main title.
        annotate(
            "text",
            x = box_x[1],
            y = box_top,
            label = paste(title_lines, collapse = "\n"),
            colour = txt_col,
            fontface = "bold",
            hjust = 0,
            vjust = 1,
            lineheight = 0.9,
            size = title_pt / .pt
        ) +
        
        # First subtitle line.
        annotate(
            "text",
            x = box_x[1],
            y = sub_y1,
            label = sub_lines[1],
            colour = txt_col,
            fontface = txt_face,
            hjust = 0,
            vjust = 1,
            size = sub_pt / .pt
        ) +
        
        # Second subtitle line.
        annotate(
            "text",
            x = box_x[1],
            y = sub_y2,
            label = sub_lines[2],
            colour = sub2_col,
            fontface = txt_face,
            hjust = 0,
            vjust = 1,
            size = sub_pt / .pt
        ) +
        
        # Continuous cold-to-warm color scales.
        # The same palette is used for bars and the trend arrow.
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
        
        # Fixed aspect ratio preserves circular geometry.
        # expand = FALSE prevents automatic axis padding.
        # clip = "off" allows graphical elements to extend beyond
        # the nominal panel boundaries when necessary.
        coord_fixed(
            xlim = xlim,
            ylim = ylim,
            expand = FALSE,
            clip = "off"
        ) +
        
        theme_void() +
        
        theme(
            plot.background = element_rect(
                fill = "white",
                colour = NA
            ),
            panel.background = element_rect(
                fill = "white",
                colour = NA
            ),
            plot.margin = margin(0, 0, 0, 0)
        )
    
    
    # 15. DISPLAY AND EXPORT -------------------------------------
    
    # Derive figure height from the actual plot aspect ratio.
    # This keeps the final SVG proportional to the plotting area.
    
    fig_height <- fig_width * diff(ylim) / diff(xlim)
    
    # Display the plot in the current graphics device.
    
    # print(p)
    
    # Export the artwork as a vector SVG.
    # Vector output preserves sharp text, polygons and lines
    # at any resolution.
    
    ggsave(
        "square_artwork.svg",
        p,
        width = fig_width,
        height = fig_height
    )
}
