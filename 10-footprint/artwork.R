#!/usr/bin/env Rscript

# CO2 cartogram: emissions represented as "shadows" on a luminous map.
# Run the complete pipeline with a single command:
#   Rscript artwork_english.R
#
# Examples:
#   Rscript artwork_english.R --width 1920 --fps 24
#   Rscript artwork_english.R --codec 265 --audio-quality 192
#   Rscript artwork_english.R --codec av1 --audio-quality 256k
#   Rscript artwork_english.R --fps 30
#   Rscript artwork_english.R --width 1280 --batch-size 200
#   Rscript artwork_english.R --seconds 5       # preview the first 5 seconds
#   Rscript artwork_english.R --rebuild
#
# Required input files in the data/ directory:
#   data/ne.json
#   data/owid-co2-data.csv
#
# Output structure:
#   data/data.rds       data and position cache (alongside the input files)
#   frames/                PNG frames and a manifest used to resume rendering
#   output/                background, mask, audio, and final video
#
# The user only chooses the width; the height is derived from the geometric
# aspect ratio of the Equal Earth background. The background, mask, and frames
# all use the same dimensions, so the globe is never stretched.
# Each dot represents one annual block of 10 Mt. Each year, a country's share
# is determined by its population relative to the world population:
# emissions first fill the annual allowance; any excess is sent into the ocean.
# Remainders below 10 Mt are not carried over to the following year.
# If rendering is interrupted, run the same command again: valid frames are
# reused, and only missing or invalid frames are generated.
#
# Lighting: a "sun" initially shines from behind the map; as emissions accumulate,
# its glow fades and a dark overlay grows (see SUN_* / DIM_MAX).
# Layout: a uniform margin surrounds the globe (MARGIN_PX). The four corners
# outside the globe's actual outline hold: the year (top left), emissions
# for the year (top right), legend (bottom left), and data source (bottom right).


# -----------------------------------------------------------------------------
# 1. Command-line options
# -----------------------------------------------------------------------------

# Parse both --option value and --option=value forms; validate values before use.
parse_args <- function(args) {
    opts <- list(
        width = 640L, fps = 4, batch_size = 100L, seconds = NULL,
        codec = "264", audio_quality_kbps = 128L,
        rebuild = FALSE, help = FALSE
    )
    value_options <- c(
        "width", "fps", "batch-size", "seconds", "codec",
        "audio-quality", "audio-bitrate"
    )

    i <- 1L
    while (i <= length(args)) {
        arg <- args[i]
        if (arg %in% c("-h", "--help")) {
            opts$help <- TRUE
            i <- i + 1L
            next
        }
        if (arg == "--rebuild") {
            opts$rebuild <- TRUE
            i <- i + 1L
            next
        }

        parts <- strsplit(sub("^--", "", arg), "=", fixed = TRUE)[[1]]
        key <- parts[1]
        if (!startsWith(arg, "--") || !key %in% value_options) {
            stop("Unknown option: ", arg, ". Use --help to see the available options.", call. = FALSE)
        }
        if (length(parts) > 1L) {
            value <- paste(parts[-1], collapse = "=")
        } else {
            i <- i + 1L
            if (i > length(args)) stop("Missing value after --", key, call. = FALSE)
            value <- args[i]
        }

        if (key == "codec") {
            value <- tolower(trimws(value))
            if (!value %in% c("264", "265", "av1")) {
                stop("--codec accepts 264, 265, or av1.", call. = FALSE)
            }
            opts$codec <- value
        } else if (key %in% c("audio-quality", "audio-bitrate")) {
            value <- suppressWarnings(as.numeric(sub("k$", "", tolower(trimws(value)))))
            if (length(value) != 1L || !is.finite(value) || value != floor(value) ||
                value < 64 || value > 512) {
                stop("The audio bitrate must be an integer between 64 and 512 kbit/s.", call. = FALSE)
            }
            opts$audio_quality_kbps <- as.integer(value)
        } else {
            value <- suppressWarnings(as.numeric(value))
            if (length(value) != 1L || !is.finite(value) || value <= 0) {
                stop("Invalid value for --", key, ".", call. = FALSE)
            }
            if (key %in% c("width", "batch-size") && value != floor(value)) {
                stop("--", key, " must be an integer.", call. = FALSE)
            }
            if (key == "width" && (value < 2 || value %% 2 != 0)) {
                stop("--width must be an even integer of at least 2.", call. = FALSE)
            }
            if (key == "batch-size" && value < 1) {
                stop("--batch-size must be at least 1.", call. = FALSE)
            }
            option_name <- switch(
                key,
                width = "width",
                fps = "fps",
                `batch-size` = "batch_size",
                seconds = "seconds"
            )
            opts[[option_name]] <- if (key %in% c("width", "batch-size")) {
                as.integer(value)
            } else {
                value
            }
        }
        i <- i + 1L
    }
    opts
}

print_help <- function() {
    cat(
        "Usage: Rscript artwork_english.R [options]\n\n",
        "  --width N          Video width; automatic height (default 640)\n",
        "  --fps N            Frames per second (default 4)\n",
        "  --batch-size N     Frames per batch (default 100)\n",
        "  --seconds N        Render the first N seconds (default: full duration)\n",
        "  --codec C          264, 265, or av1 (default 264)\n",
        "  --audio-quality N  AAC bitrate, 64-512 kbit/s (default 128)\n",
        "  --audio-bitrate N Alias for --audio-quality\n",
        "  --rebuild          Rebuild the cache and all outputs\n",
        "  -h, --help         Show this help\n\n",
        "Each dot represents 10 Mt; the per-capita allowance is recalculated every year.\n",
        sep = ""
    )
}

opts <- parse_args(commandArgs(trailingOnly = TRUE))
if (opts$help) {
    print_help()
    quit(save = "no", status = 0L)
}


# -----------------------------------------------------------------------------
# 2. Dependencies and artwork parameters
# -----------------------------------------------------------------------------

packages <- c("sf", "dplyr", "readr", "png", "ragg")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
    stop(
        "Install these R packages first: ",
        paste(missing_packages, collapse = ", "),
        call. = FALSE
    )
}

suppressPackageStartupMessages({
    library(sf)
    library(dplyr)
    library(readr)
    library(png)
})

sf_use_s2(FALSE)

# Artwork parameters: visual and emissions-related values are kept unchanged.
BUDGET <- 20000  # Mt of CO2 per year
K      <- 10     # Mt of CO2 represented by each dot, within or over the allowance
KAUD   <- 100    # Mt of CO2 per audible click
LIFE   <- 3.0    # seconds of dot lifetime
FADE   <- 1.0    # seconds of final fade-out
FLIGHT <- 0.6    # seconds of travel toward the ocean
CEX    <- 0.8    # dot size at the 1280 px reference width
FADEIN <- 0.5    # seconds of gradual fade-in
DRIFT  <- c(12, 40)  # px/s at the reference size: drift speed over the oceans

# Lighting: an initial sun behind the map and a gradually darkening overlay.
SUN_STRENGTH <- 1.0    # initial glow strength (0 = off)
SUN_FADE     <- 0.30   # shadow level at which the glow is completely off
DIM_MAX      <- 0.50   # dark overlay opacity in 2025 (0 = no darkening)
LIGHT_GAMMA  <- 0.55   # <1: light fades earlier; 1: follows cumulative emissions linearly

# Margin and information corners. Pixel values are defined relative to a 1280 px
# width and scale with --width, keeping the composition consistent at every resolution.
MARGIN_PX     <- 15    # margin around the globe, equal on left/right/top/bottom
CORNER_GAP_PX <- 25    # minimum distance between corner text and the globe outline
TEXT_ALPHA    <- 0.88  # text opacity
FONT_FAMILY   <- "sans"
NUM_BIG_MARK  <- ","   # thousands separator in the emissions value
LABEL_UNIT    <- "Mt CO\u2082"
LABEL_NAME    <- "Annual Global Emissions"
LABEL_SOURCE  <- c("Data Source:", "Our World in Data",
                   "CO\u2082 and Greenhouse Gas", "Emissions Dataset")
# Legend (bottom left): audio, dot, then land/ocean key in a smaller font.
LABEL_LEG_AUDIO <- sprintf("1 click = %g Mt CO\u2082", KAUD)
LABEL_LEG_DOT   <- sprintf("1 dot = %g Mt CO\u2082", K)
LABEL_LEG_LAND  <- "Inside borders: fair share"       # dots that stay inside the borders
LABEL_LEG_OCEAN <- "Outside borders: excess emissions" # dots sent outside the borders
LEGEND_SMALL_REL <- 0.62  # font size of the last two rows relative to the rows above

YEAR_START <- 1850
YEAR_END   <- 2025
NY         <- YEAR_END - YEAR_START + 1L
YEAR_SEC   <- 0.35
FADE_END   <- 1.5
HOLD       <- 1.5
SR         <- 48000 # Audio sample rate in Hz.
SEED       <- 42L

# Historical 720p rendering reference: preserves the previous formula for s.
REFERENCE_WIDTH  <- 1280L
REFERENCE_HEIGHT <- 720L

# The background aspect ratio is derived from the actual Equal Earth projection bounds.
make_globe_geometry <- function() {
    lat <- seq(-90, 90, length.out = 200)
    st_sfc(
        st_polygon(list(rbind(
            cbind(-180, lat),
            cbind(180, rev(lat)),
            c(-180, -90)
        ))),
        crs = 4326
    ) |> st_transform("+proj=eqearth") |> st_make_valid()
}

GLOBE_GEOMETRY <- make_globe_geometry()
GLOBE_BBOX <- st_bbox(GLOBE_GEOMETRY)
GEO_XLIM <- c(unname(GLOBE_BBOX[["xmin"]]), unname(GLOBE_BBOX[["xmax"]]))
GEO_YLIM <- c(unname(GLOBE_BBOX[["ymin"]]), unname(GLOBE_BBOX[["ymax"]]))
GEO_ASPECT <- diff(GEO_XLIM) / diff(GEO_YLIM)

# The reference aspect ratio determines the height from the width alone.
# The height is rounded down to an even number for yuv420p.
# The actual W/H ratio is then used to extend only the X limits:
# the globe always retains its geometry and is neither stretched nor cropped.
REFERENCE_BG_HEIGHT <- max(
    2L,
    as.integer(2L * floor((REFERENCE_WIDTH / GEO_ASPECT) / 2L))
)
REFERENCE_BG_ASPECT <- REFERENCE_WIDTH / REFERENCE_BG_HEIGHT

W <- opts$width
FPS <- opts$fps

# The globe occupies W - 2*margin in width, preserving its geometric aspect ratio;
# the canvas height is the globe height plus the same margin above and below
# (rounded to an even number for yuv420p).
M_PX <- as.integer(round(MARGIN_PX * W / REFERENCE_WIDTH))
GLOBE_PX_W <- W - 2L * M_PX
if (GLOBE_PX_W < 2L) {
    stop("--width is too small for the required margin.", call. = FALSE)
}
H <- max(2L, as.integer(2L * round((GLOBE_PX_W / GEO_ASPECT + 2 * M_PX) / 2)))

# The background, mask, and frames share the final canvas aspect ratio.
BG_ASPECT <- W / H

# Uniform scale (pixels per map unit): the globe is not distorted.
SCENE_SCALE <- GLOBE_PX_W / diff(GEO_XLIM)
SCENE_XLIM <- mean(GEO_XLIM) + c(-0.5, 0.5) * W / SCENE_SCALE
SCENE_YLIM <- mean(GEO_YLIM) + c(-0.5, 0.5) * H / SCENE_SCALE

POINT_CEX <- CEX * (W / REFERENCE_WIDTH)

T_END <- NY * YEAR_SEC
FULL_DURATION <- T_END + HOLD
RENDER_DURATION <- if (is.null(opts$seconds)) FULL_DURATION else min(opts$seconds, FULL_DURATION)
NFR <- as.integer(ceiling(RENDER_DURATION * FPS))
if (!is.null(opts$seconds) && opts$seconds > FULL_DURATION) {
    message(sprintf(
        "--seconds %.3g exceeds the artwork duration; using the full duration of %.3f seconds.",
        opts$seconds, FULL_DURATION
    ))
}
message(sprintf(
    "Video format: %d x %d px (background %.5f:1), %.3g fps; render duration %.3f s%s.",
    W, H, BG_ASPECT, FPS, RENDER_DURATION,
    if (is.null(opts$seconds)) " (full)" else " (limited preview)"
))

INPUT_WORLD <- file.path("data", "ne.json")
INPUT_CO2   <- file.path("data", "owid-co2-data.csv")

DATA_CACHE <- file.path("data", "data.rds")
FRAME_DIR <- "frames"
OUTPUT_DIR <- "output"
BG_FILE <- file.path(OUTPUT_DIR, "bg.png")
MASK_FILE <- file.path(OUTPUT_DIR, "mask.png")
BG_MANIFEST_FILE <- file.path(OUTPUT_DIR, "background_manifest.rds")
AUDIO_FILE <- file.path(OUTPUT_DIR, "clicks.wav")
VIDEO_FILE <- file.path(OUTPUT_DIR, "artwork.mp4")
VIDEO_TMP <- file.path(OUTPUT_DIR, "artwork.tmp.mp4")

if (!all(file.exists(c(INPUT_WORLD, INPUT_CO2)))) {
    stop(
        "Input files not found. Required files:\n  ", INPUT_WORLD,
        "\n  ", INPUT_CO2,
        "\nRun the script from the project working directory.",
        call. = FALSE
    )
}
FFMPEG <- Sys.which("ffmpeg")
if (!nzchar(FFMPEG)) {
    stop("ffmpeg was not found in PATH. Install it before running the pipeline.", call. = FALSE)
}

# Select an encoder that is actually available in the ffmpeg build. For AV1,
# prefer SVT-AV1 and use libaom as a compatible fallback.
ffmpeg_encoder_list <- tryCatch(
    system2(FFMPEG, c("-hide_banner", "-encoders"), stdout = TRUE, stderr = TRUE),
    error = function(e) character()
)
ffmpeg_encoder_text <- paste(ffmpeg_encoder_list, collapse = "\n")
has_ffmpeg_encoder <- function(name) {
    grepl(paste0("(^|\\s)", name, "(\\s|$)"), ffmpeg_encoder_text, perl = TRUE)
}

if (opts$codec == "264") {
    if (!has_ffmpeg_encoder("libx264")) {
        stop("This ffmpeg build does not include libx264 (H.264).", call. = FALSE)
    }
    VIDEO_ENCODER <- "libx264"
    VIDEO_ENCODER_ARGS <- c("-preset", "medium", "-crf", "22")
    VIDEO_CODEC_TAG <- character()
    VIDEO_QUALITY_DESCRIPTION <- "CRF 22"
} else if (opts$codec == "265") {
    if (!has_ffmpeg_encoder("libx265")) {
        stop("This ffmpeg build does not include libx265 (H.265/HEVC).", call. = FALSE)
    }
    VIDEO_ENCODER <- "libx265"
    VIDEO_ENCODER_ARGS <- c("-preset", "medium", "-crf", "26")
    VIDEO_CODEC_TAG <- c("-tag:v", "hvc1")
    VIDEO_QUALITY_DESCRIPTION <- "CRF 26"
} else {
    if (has_ffmpeg_encoder("libsvtav1")) {
        VIDEO_ENCODER <- "libsvtav1"
        VIDEO_ENCODER_ARGS <- c("-preset", "8", "-crf", "35")
        VIDEO_QUALITY_DESCRIPTION <- "SVT-AV1 CRF 35, preset 8"
    } else if (has_ffmpeg_encoder("libaom-av1")) {
        VIDEO_ENCODER <- "libaom-av1"
        VIDEO_ENCODER_ARGS <- c("-cpu-used", "6", "-crf", "30", "-b:v", "0")
        VIDEO_QUALITY_DESCRIPTION <- "libaom AV1 CRF 30, cpu-used 6"
    } else {
        stop("This ffmpeg build does not include an AV1 encoder (libsvtav1 or libaom-av1).", call. = FALSE)
    }
    VIDEO_CODEC_TAG <- c("-tag:v", "av01")
}

AUDIO_BITRATE <- paste0(opts$audio_quality_kbps, "k")
message(sprintf(
    "Selected encoding: %s (%s); AAC audio %s.",
    toupper(opts$codec), VIDEO_QUALITY_DESCRIPTION, AUDIO_BITRATE
))


# -----------------------------------------------------------------------------
# 3. Cache, file signatures, and graphics helpers
# -----------------------------------------------------------------------------

CACHE_VERSION <- 12L

# The cache signature ties prepared data to both input-file contents and key parameters.
make_data_signature <- function() {
    hashes <- tools::md5sum(c(INPUT_WORLD, INPUT_CO2))
    list(
        version = CACHE_VERSION,
        input_md5 = unname(hashes),
        parameters = list(
            BUDGET = BUDGET,
            K = K,
            DRIFT = DRIFT,
            YEAR_START = YEAR_START,
            YEAR_END = YEAR_END,
            YEAR_SEC = YEAR_SEC,
            SEED = SEED,
            REFERENCE_WIDTH = REFERENCE_WIDTH,
            REFERENCE_HEIGHT = REFERENCE_HEIGHT,
            REFERENCE_BG_HEIGHT = REFERENCE_BG_HEIGHT,
            GEO_ASPECT = GEO_ASPECT
        )
    )
}

make_background_signature <- function() {
    list(
        version = 2L,
        world_md5 = unname(tools::md5sum(INPUT_WORLD)),
        canvas = c(width = W, height = H),
        margin = M_PX,
        aspect = BG_ASPECT
    )
}

make_frame_signature <- function(data_signature, background_signature) {
    list(
        data = data_signature,
        background = background_signature,
        output = list(
            width = W, height = H, fps = FPS,
            duration = RENDER_DURATION, nfr = NFR
        ),
        visual = list(
            CEX = CEX,
            LIFE = LIFE,
            FADE = FADE,
            FLIGHT = FLIGHT,
            FADEIN = FADEIN,
            FADE_END = FADE_END,
            HOLD = HOLD,
            SUN_STRENGTH = SUN_STRENGTH,
            SUN_FADE = SUN_FADE,
            DIM_MAX = DIM_MAX,
            LIGHT_GAMMA = LIGHT_GAMMA,
            KAUD = KAUD,
            MARGIN = M_PX,
            CORNER_GAP_PX = CORNER_GAP_PX,
            TEXT_ALPHA = TEXT_ALPHA,
            FONT_FAMILY = FONT_FAMILY,
            NUM_BIG_MARK = NUM_BIG_MARK,
            LABELS = c(LABEL_UNIT, LABEL_NAME, LABEL_SOURCE,
                       LABEL_LEG_AUDIO, LABEL_LEG_DOT, LABEL_LEG_LAND, LABEL_LEG_OCEAN),
            LEGEND_SMALL_REL = LEGEND_SMALL_REL,
            LEGEND_LAYOUT = 4L
        )
    )
}

# Write to a temporary file first, then rename it so interrupted writes do not leave partial outputs.
atomic_write <- function(path, writer) {
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    tmp <- tempfile(".tmp-", tmpdir = dirname(path), fileext = paste0(".", tools::file_ext(path)))
    on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
    writer(tmp)
    if (!file.exists(tmp)) stop("The temporary file was not created: ", path, call. = FALSE)
    if (file.exists(path)) unlink(path)
    if (!file.rename(tmp, path)) stop("Unable to save ", path, call. = FALSE)
    invisible(path)
}

atomic_save_rds <- function(object, path) {
    atomic_write(path, function(tmp) saveRDS(object, tmp))
}

atomic_png <- function(path, draw) atomic_write(path, draw)

# All visual elements use the final W x H canvas without distorting the globe.
draw_canvas <- function(file, background, xlim, ylim, draw) {
    ragg::agg_png(
        file, width = W, height = H, res = 96,
        background = background
    )
    device_open <- TRUE
    on.exit(if (device_open) dev.off(), add = TRUE)

    par(mar = rep(0, 4), oma = rep(0, 4), bg = background)
    plot.new()
    plot.window(xlim, ylim, xaxs = "i", yaxs = "i", asp = 1)
    draw()

    dev.off()
    device_open <- FALSE
}

read_rds_or_null <- function(path) {
    if (!file.exists(path)) return(NULL)
    tryCatch(readRDS(path), error = function(e) NULL)
}

# Validate the PNG header and its stored dimensions without decoding the full image.
is_valid_png <- function(path, width, height) {
    tryCatch({
        info <- file.info(path)
        if (is.na(info$size) || info$size < 100) return(FALSE)

        con <- file(path, "rb")
        on.exit(close(con), add = TRUE)
        hdr <- readBin(con, what = "raw", n = 24L)
        if (length(hdr) != 24L) return(FALSE)
        if (!identical(hdr[1:8], as.raw(c(137, 80, 78, 71, 13, 10, 26, 10)))) return(FALSE)
        if (rawToChar(hdr[13:16]) != "IHDR") return(FALSE)

        read_u32 <- function(x) {
            sum(as.numeric(as.integer(x)) * c(256^3, 256^2, 256, 1))
        }
        read_u32(hdr[17:20]) == width && read_u32(hdr[21:24]) == height
    }, error = function(e) FALSE)
}


# -----------------------------------------------------------------------------
# 4. Events: one dot for each complete annual 10 Mt block
# -----------------------------------------------------------------------------

# Each event marks the completion of a K Mt block within a single
# country-year. Remainders are not carried across years. OWID totals are annual,
# so the within-year event time is interpolated uniformly.
make_mass_events <- function(inside, outside) {
    if (!identical(dim(inside), dim(outside))) {
        stop("The within-/over-budget matrices have different dimensions.", call. = FALSE)
    }

    events <- list()
    tolerance <- 1e-9

    for (cid in seq_len(nrow(inside))) {
        for (year_id in seq_len(ncol(inside))) {
            inside_mt <- max(0, inside[cid, year_id])
            outside_mt <- max(0, outside[cid, year_id])
            total_mt <- inside_mt + outside_mt
            if (total_mt <= 0) next

            for (kind in 0:1) {
                mass <- if (kind == 0L) inside_mt else outside_mt
                n_points <- as.integer(floor((mass + tolerance) / K))
                if (n_points == 0L) next

                # Excess blocks are completed only after
                # the same country has used its full within-budget allowance for that year.
                crossed_mass <- seq_len(n_points) * K + (if (kind == 1L) inside_mt else 0)
                if (any(crossed_mass > total_mt + 1e-7) ||
                    (kind == 0L && any(crossed_mass > inside_mt + 1e-7)) ||
                    (kind == 1L && any(crossed_mass <= inside_mt + 1e-7))) {
                    stop("A 10 Mt block was assigned to the wrong category.", call. = FALSE)
                }

                fraction <- pmin(1, pmax(0, crossed_mass / total_mt))
                events[[length(events) + 1L]] <- data.frame(
                    cid = rep.int(cid, n_points),
                    kind = rep.int(kind, n_points),
                    tb = ((year_id - 1L) + fraction) * YEAR_SEC
                )
            }
        }
    }

    if (!length(events)) {
        return(data.frame(cid = integer(), kind = integer(), tb = double()))
    }
    dplyr::bind_rows(events)
}

# Strict geometric sampling: there is no centroid fallback and no
# reuse of pixel pools. If the geometry cannot be sampled, execution stops.
sample_geometry_xy <- function(geometry, n, label) {
    n <- as.integer(n)
    if (n <= 0L) return(matrix(numeric(), nrow = 0L, ncol = 2L))

    sampled <- tryCatch(
        st_sample(geometry, size = n, type = "random", exact = TRUE),
        error = function(e) {
            stop("Sampling failed in ", label, ": ", conditionMessage(e), call. = FALSE)
        }
    )
    xy <- tryCatch(
        st_coordinates(sampled)[, 1:2, drop = FALSE],
        error = function(e) NULL
    )

    if (is.null(xy) || nrow(xy) != n || any(!is.finite(xy))) {
        stop(
            "The geometry of ", label, " did not return exactly ", n,
            " valid coordinates. No replacement points were fabricated.",
            call. = FALSE
        )
    }
    xy
}


# -----------------------------------------------------------------------------
# 5. Data, annual thresholds, and geographic positions
# -----------------------------------------------------------------------------

# Build the country-year emission tables, split each year into allowance/excess, then place dots.
prepare_data <- function(signature) {
    set.seed(SEED)
    message("Preparing data, geometries, and points...")

    world_source <- st_read(INPUT_WORLD, quiet = TRUE) |>
        st_make_valid() |>
        st_transform("+proj=eqearth")

    globe <- GLOBE_GEOMETRY
    # The globe fills the available height. The coordinate aspect ratio matches
    # the physical background aspect ratio, so the projection is not distorted.
    # The data cache remains independent of the export resolution.
    reference_aspect <- REFERENCE_BG_ASPECT
    reference_xspan <- diff(GEO_YLIM) * reference_aspect
    xlim <- mean(GEO_XLIM) + c(-0.5, 0.5) * reference_xspan
    ylim <- GEO_YLIM

    world <- world_source |>
        filter(ADM0_A3 != "ATA") |>
        mutate(
            iso = ifelse(ISO_A3_EH != "-99", ISO_A3_EH, ADM0_A3),
            iso = ifelse(iso == "KOS", "OWID_KOS", iso)
        ) |>
        filter(!is.na(iso), iso != "-99") |>
        select(iso, NAME) |>
        group_by(iso) |>
        summarise(NAME = dplyr::first(NAME), do_union = TRUE, .groups = "drop")

    if (nrow(world) == 0L) stop("No countries are available in the Natural Earth file.", call. = FALSE)

    # 1) Per-capita emissions and the within-/over-budget split.
    years <- YEAR_START:YEAR_END
    raw <- read_csv(
        INPUT_CO2,
        show_col_types = FALSE,
        col_select = c(country, iso_code, year, co2, population)
    ) |>
        filter(year >= YEAR_START, year <= YEAR_END)

    # The World row is used to calculate the global threshold, but is not mapped as a country.
    d <- raw |> filter(!is.na(iso_code), country != "World")
    duplicate_keys <- d |> count(iso_code, year) |> filter(n > 1L)
    if (nrow(duplicate_keys)) {
        examples <- paste(
            head(paste0(duplicate_keys$iso_code, "/", duplicate_keys$year), 8L),
            collapse = ", "
        )
        stop(
            "The CSV contains multiple rows for the same iso_code/year: ", examples,
            ". Potentially duplicated data will not be aggregated automatically.",
            call. = FALSE
        )
    }

    world_rows <- raw |> filter(country == "World")
    if (anyDuplicated(world_rows$year)) {
        stop("The CSV contains multiple World rows for the same year.", call. = FALSE)
    }
    wpop <- world_rows$population[match(years, world_rows$year)]
    world_co2 <- world_rows$co2[match(years, world_rows$year)]
    invalid_world_pop <- is.na(wpop) | !is.finite(wpop) | wpop <= 0
    if (any(invalid_world_pop)) {
        bad_years <- paste(years[invalid_world_pop], collapse = ", ")
        stop(
            "World population is missing or invalid for the following years: ", bad_years,
            ". The denominator is not estimated by summing countries: the threshold must use OWID world population.",
            call. = FALSE
        )
    }
    # Convert the global Mt budget to tonnes, then divide by world population.
    # THR is therefore the annual allowance in tonnes of CO2 per person.
    THR <- BUDGET * 1e6 / wpop
    cat(
        "Per-capita threshold (t/person):",
        paste(
            sprintf(
                "%d=%.1f",
                c(1850, 1900, 1950, 1990, 2025),
                THR[c(1850, 1900, 1950, 1990, 2025) - YEAR_START + 1L]
            ),
            collapse = "  "
        ),
        "\n"
    )

    # OWID emissions with ISO codes absent from Natural Earth are not included in
    # the map. The World series has already been excluded from d and is not treated as a country.
    unmapped <- d |>
        filter(!iso_code %in% world$iso, !is.na(co2), co2 > 0) |>
        group_by(iso_code) |>
        summarise(co2_mt = sum(co2, na.rm = TRUE), .groups = "drop") |>
        arrange(desc(co2_mt))
    if (nrow(unmapped)) {
        cat(sprintf(
            "OWID emissions not mapped (ISO codes without a polygon): %.1f Mt across %d codes.\n",
            sum(unmapped$co2_mt), nrow(unmapped)
        ))
        cat("Main unmapped codes:",
            paste(head(paste0(unmapped$iso_code, "=", round(unmapped$co2_mt)), 8L),
                  collapse = "  "), "\n")
    }

    g <- expand.grid(cid = seq_len(nrow(world)), year = years) |>
        mutate(iso = world$iso[cid]) |>
        left_join(d, by = c("iso" = "iso_code", "year")) |>
        mutate(
            co2 = pmax(0, coalesce(co2, 0)),
            population_ok = !is.na(population) & is.finite(population) & population > 0,
            world_population = wpop[year - YEAR_START + 1L],
            world_total_co2 = world_co2[year - YEAR_START + 1L],
            thr = THR[year - YEAR_START + 1L],
            # Convert the per-person allowance back to Mt for each country-year.
            country_budget_mt = ifelse(
                population_ok, thr * population / 1e6, NA_real_
            )
        )

    # Conservative rule: if a country's population is missing or invalid,
    # its allowance for that country-year cannot be calculated. In this case,
    # all emissions are kept within the allowance and no arbitrary excess is assigned.
    bad_population <- g |>
        filter(co2 > 0, !population_ok) |>
        select(iso, year, co2, population) |>
        arrange(year, iso)
    if (nrow(bad_population)) {
        examples <- paste(
            head(paste0(bad_population$iso, "-", bad_population$year,
                        " (", round(bad_population$co2, 2), " Mt)"), 12L),
            collapse = ", "
        )
        message(
            sprintf(
                paste0(
                    "WARNING: %d country-year observations with positive emissions and missing/invalid population ",
                    "(%.2f Mt in total) are conservatively assigned entirely within the allowance. Examples: %s"
                ),
                nrow(bad_population), sum(bad_population$co2, na.rm = TRUE), examples
            )
        )
    }

    g <- g |>
        mutate(
            # Split emissions at the country-year allowance; preserve the total mass.
            inside = ifelse(population_ok, pmin(co2, country_budget_mt), co2),
            outside = ifelse(population_ok, pmax(0, co2 - inside), 0)
        ) |>
        arrange(year, cid)

    split_error <- max(abs(g$co2 - g$inside - g$outside), na.rm = TRUE)
    if (!is.finite(split_error) || split_error > 1e-7) {
        stop("Error in the within-/over-budget split: mass was not conserved.", call. = FALSE)
    }

    matrix_by_country_year <- function(x) matrix(x, nrow = nrow(world), ncol = NY)
    INSIDE <- matrix_by_country_year(g$inside)
    OUTSIDE <- matrix_by_country_year(g$outside)
    CO2 <- matrix_by_country_year(g$co2)

    total_co2 <- sum(g$co2, na.rm = TRUE)
    excess_share <- if (total_co2 > 0) 100 * sum(g$outside, na.rm = TRUE) / total_co2 else NA_real_
    cat(sprintf(
        "Mapped emissions %d-%d: %.0f Mt; over budget: %.1f%%\n",
        YEAR_START, YEAR_END, total_co2, excess_share
    ))

    # Annual country allowance = global budget multiplied by the country's population share.
    yearly_audit <- g |>
        group_by(year) |>
        summarise(
            world_population = first(world_population),
            threshold_t_person = first(thr),
            mapped_population = sum(ifelse(population_ok, population, 0), na.rm = TRUE),
            mapped_budget_mt = sum(country_budget_mt, na.rm = TRUE),
            co2_mt = sum(co2, na.rm = TRUE),
            inside_mt = sum(inside, na.rm = TRUE),
            outside_mt = sum(outside, na.rm = TRUE),
            missing_population_co2_mt = sum(ifelse(!population_ok, co2, 0), na.rm = TRUE),
            world_total_co2 = first(world_total_co2),
            .groups = "drop"
        ) |>
        mutate(
            population_coverage_pct = 100 * mapped_population / world_population,
            outside_share_pct = ifelse(co2_mt > 0, 100 * outside_mt / co2_mt, 0),
            mapped_co2_coverage_pct = ifelse(
                !is.na(world_total_co2) & world_total_co2 > 0,
                100 * co2_mt / world_total_co2,
                NA_real_
            )
        )

    key_years <- yearly_audit |>
        filter(year %in% c(1850, 1900, 1950, 1990, 2025))
    cat("\nAnnual allowance check (population and excess share):\n")
    print(
        key_years |>
            transmute(
                year,
                world_pop_mln = round(world_population / 1e6, 1),
                threshold_t_person = round(threshold_t_person, 2),
                mapped_country_budget_Mt = round(mapped_budget_mt),
                emissions_Mt = round(co2_mt),
                within_budget_Mt = round(inside_mt),
                within_budget_missing_population_Mt = round(missing_population_co2_mt, 2),
                over_budget_Mt = round(outside_mt),
                over_budget_pct = round(outside_share_pct, 1),
                population_coverage_pct = round(population_coverage_pct, 1),
                emissions_coverage_pct = round(mapped_co2_coverage_pct, 1)
            ),
        n = Inf,
        row.names = FALSE
    )

    over_coverage <- yearly_audit |>
        filter(population_coverage_pct > 103)
    if (nrow(over_coverage)) {
        bad <- paste(
            paste0(over_coverage$year, "=", round(over_coverage$population_coverage_pct, 1), "%"),
            collapse = ", "
        )
        stop(
            "The summed population of mapped countries exceeds World by more than 3%: ", bad,
            ". Likely overlapping/duplicated ISO entities; stopping to avoid allocating more than the global budget.",
            call. = FALSE
        )
    }
    low_coverage <- yearly_audit |>
        filter(population_coverage_pct < 97)
    if (nrow(low_coverage)) {
        warning(
            "The population of mapped countries is more than 3% below World in some years. ",
            "The global allowance assigned to the countries shown is therefore below BUDGET; ",
            "check for ISO codes missing from Natural Earth/OWID.",
            call. = FALSE
        )
    }
    co2_coverage <- yearly_audit$mapped_co2_coverage_pct
    if (any(is.finite(co2_coverage) & (co2_coverage < 97 | co2_coverage > 103))) {
        message(
            "Note: emissions from mapped countries differ from the World total by more than 3%. ",
            "Emissions without a polygon are excluded from the dots; check the ISO codes listed above."
        )
    }

    # One dot for each complete 10 Mt block; the count resets every year.
    dots <- make_mass_events(INSIDE, OUTSIDE)
    inside_count <- floor((INSIDE + 1e-9) / K)
    outside_count <- floor((OUTSIDE + 1e-9) / K)
    if (sum(dots$kind == 0L) != sum(inside_count) ||
        sum(dots$kind == 1L) != sum(outside_count)) {
        stop("The 10 Mt dot count is inconsistent with the emission totals.", call. = FALSE)
    }

    # Main invariant: for each country-year, within-budget dots cannot represent
    # more than floor(annual allowance / K) blocks of K Mt.
    country_budget <- matrix(g$country_budget_mt, nrow = nrow(world), ncol = NY)
    population_valid <- matrix(g$population_ok, nrow = nrow(world), ncol = NY)
    inside_represented <- inside_count * K
    outside_represented <- outside_count * K
    inside_point_cap <- floor((country_budget + 1e-9) / K)
    if (any(population_valid & inside_count > inside_point_cap, na.rm = TRUE)) {
        stop("Within-budget dots exceed the annual allowance for at least one country.", call. = FALSE)
    }
    if (any(outside_represented > OUTSIDE + 1e-7, na.rm = TRUE)) {
        stop("Over-budget dots exceed the available excess emissions.", call. = FALSE)
    }

    pixel_x <- REFERENCE_WIDTH / diff(xlim)
    pixel_y <- REFERENCE_HEIGHT / diff(ylim)
    if (nrow(dots)) dots <- dots[order(dots$tb, dots$kind, dots$cid), , drop = FALSE]

    inside_residual <- INSIDE - inside_represented
    outside_residual <- OUTSIDE - outside_represented
    inside_residual[inside_residual < 0] <- 0
    outside_residual[outside_residual < 0] <- 0
    if (any(inside_residual >= K + 1e-7) || any(outside_residual >= K + 1e-7)) {
        stop("Annual remainders from the 10 Mt count are outside the expected range.", call. = FALSE)
    }

    # Per-year dot summary.
    annual_point_audit <- data.frame(
        year = years,
        inside_points = colSums(inside_count),
        outside_points = colSums(outside_count),
        inside_residual_mt = colSums(inside_residual),
        outside_residual_mt = colSums(outside_residual)
    )
    cat("\nDots per year (one dot = 10 Mt; the allowance resets every year):\n")
    print(
        annual_point_audit |>
            filter(year %in% c(1850, 1900, 1950, 1990, 2025)),
        row.names = FALSE
    )

    inside_points <- sum(dots$kind == 0L)
    outside_points <- sum(dots$kind == 1L)
    cat(
        "Within-budget dots:", inside_points, " (", inside_points * K, " Mt); remainder: ",
        round(sum(inside_residual), 2), " Mt\n",
        "Over-budget dots:", outside_points, " (", outside_points * K, " Mt); remainder: ",
        round(sum(outside_residual), 2), " Mt\n",
        "Total dots:", nrow(dots), "\n",
        sep = ""
    )

    # 4) Coordinates: each dot is sampled from the country's actual geometry.
    # OWID data is reported at country level, not geolocated. The coordinates are
    # therefore representative positions within national borders, not actual emission facilities.
    message(
        "Dot coordinates: representative samples within national borders; ",
        "OWID does not provide facility coordinates."
    )
    dots$x0 <- numeric(nrow(dots))
    dots$y0 <- numeric(nrow(dots))
    if (nrow(dots)) {
        for (cid in unique(dots$cid)) {
            idx <- which(dots$cid == cid)
            xy <- sample_geometry_xy(st_geometry(world)[cid], length(idx), paste("country", world$NAME[cid]))
            dots$x0[idx] <- xy[, 1]
            dots$y0[idx] <- xy[, 2]
        }
    }

    dots$x1 <- dots$x0
    dots$y1 <- dots$y0
    overflow_idx <- which(dots$kind == 1L)

    # 5) Build the actual ocean geometry by subtracting all land from the globe.
    # Antarctica is included in this subtraction even though it remains excluded from the drawing.
    land_union <- st_union(st_geometry(world_source))
    ocean_geometry <- st_difference(globe, land_union) |>
        st_make_valid()
    if (any(st_geometry_type(ocean_geometry) == "GEOMETRYCOLLECTION")) {
        ocean_geometry <- st_collection_extract(ocean_geometry, "POLYGON", warn = FALSE)
    }
    if (length(ocean_geometry) == 0L || all(st_is_empty(ocean_geometry))) {
        stop("A valid ocean geometry could not be derived.", call. = FALSE)
    }

    if (length(overflow_idx)) {
        ocean_xy <- sample_geometry_xy(ocean_geometry, length(overflow_idx), "ocean")
        dots$x1[overflow_idx] <- ocean_xy[, 1]
        dots$y1[overflow_idx] <- ocean_xy[, 2]
    }

    # 6) Random but reproducible drift, measured in background pixels per second.
    dots$vx <- numeric(nrow(dots))
    dots$vy <- numeric(nrow(dots))
    if (length(overflow_idx)) {
        angles <- runif(length(overflow_idx), 0, 2 * pi)
        speeds <- runif(length(overflow_idx), DRIFT[1], DRIFT[2])
        dots$vx[overflow_idx] <- cos(angles) * speeds / pixel_x
        dots$vy[overflow_idx] <- sin(angles) * speeds / pixel_y
    }

    prepared <- list(
        dots = dots,
        CO2 = CO2,
        CX = st_coordinates(st_centroid(st_geometry(world)))[, 1],
        XLIM = xlim,
        YLIM = ylim,
        WORLD = st_geometry(world),
        GLOBE = globe,
        signature = signature
    )

    atomic_save_rds(prepared, DATA_CACHE)
    message("Data preparation complete and saved to ", DATA_CACHE)
    prepared
}


# -----------------------------------------------------------------------------
# 6. Background and mask: exactly the same resolution as the final frames
# -----------------------------------------------------------------------------

prepare_backgrounds <- function(prepared) {
    message(sprintf("Preparing background and mask at the final resolution of %d x %d...", W, H))

    nx <- W
    ny <- H
    u <- seq(0, 1, length.out = nx)
    v <- seq(1, 0, length.out = ny)
    lights <- list(
        c(0.15, 0.70, 0.35),
        c(0.48, 0.35, 0.45),
        c(0.78, 0.75, 0.40),
        c(0.62, 0.15, 0.30),
        c(0.90, 0.30, 0.25)
    )

    Lm <- matrix(0.93, ny, nx)
    for (light in lights) {
        Lm <- Lm + 0.07 * exp(-(
            outer(v, u, function(vv, uu) {
                (uu - light[1])^2 * BG_ASPECT^2 + (vv - light[2])^2
            })
        ) / (2 * light[3]^2 * 0.12))
    }
    Lm <- pmin(Lm, 1)
    raster_background <- as.raster(matrix(rgb(Lm, Lm * 0.985, Lm * 0.93), ny, nx))

    atomic_png(BG_FILE, function(file) {
        draw_canvas(file, "black", prepared$XLIM, prepared$YLIM, function() {
            rasterImage(
                raster_background,
                prepared$XLIM[1], prepared$YLIM[1],
                prepared$XLIM[2], prepared$YLIM[2],
                interpolate = TRUE
            )
            plot(prepared$GLOBE, add = TRUE, col = rgb(1, 1, 1, 0.20),
                 border = rgb(0.6, 0.6, 0.55, 0.5), lwd = 0.6)
            plot(prepared$WORLD, add = TRUE, col = rgb(1, 1, 0.98, 0.6),
                 border = rgb(0.55, 0.55, 0.5, 0.55), lwd = 0.4)
        })
    })

    atomic_png(MASK_FILE, function(file) {
        draw_canvas(file, "white", prepared$XLIM, prepared$YLIM, function() {
            plot(prepared$GLOBE, add = TRUE, col = gray(0.5), border = NA)
            plot(prepared$WORLD, add = TRUE, col = "black", border = NA)
        })
    })

    if (!is_valid_png(BG_FILE, W, H) || !is_valid_png(MASK_FILE, W, H)) {
        stop(
            "The background or mask does not have the expected resolution ", W, " x ", H, ".",
            call. = FALSE
        )
    }
    message("Background and mask ready: ", W, " x ", H, " px.")
    invisible(NULL)
}


# -----------------------------------------------------------------------------
# 7. Frame generation: caching, validation, and resuming
# -----------------------------------------------------------------------------

# Shadow level in [0, 1] at time tt: cumulative emissions / total emissions.
# Always use the full time series, even with --seconds, so the preview matches
# the beginning of a full render.
make_light_fn <- function(CO2) {
    cum <- cumsum(colSums(CO2))
    total <- max(cum[length(cum)], 1e-9)
    xs <- c(0, seq_len(NY) * YEAR_SEC)
    ys <- c(0, cum / total)
    function(tt) approx(xs, ys, xout = tt, rule = 2)$y^LIGHT_GAMMA
}

# Sun behind the map (initial glow) and dark overlay (accumulated shadow).
draw_light <- function(shade, xlim, ylim) {
    sun <- SUN_STRENGTH * (1 - min(1, shade / SUN_FADE))^2
    if (sun > 0.005) {
        rect(xlim[1], ylim[1], xlim[2], ylim[2],
             col = rgb(1, 0.995, 0.98, min(1, 0.22 * sun)), border = NA)
        n_glow <- 24L
        radius <- 0.8 * diff(ylim) * (n_glow:1) / n_glow   # from largest to smallest
        symbols(
            rep(mean(xlim), n_glow), rep(mean(ylim), n_glow),
            circles = radius, inches = FALSE, add = TRUE, fg = NA,
            bg = rep(rgb(1, 0.985, 0.95, min(1, 0.035 * sun)), n_glow)
        )
    }
    dim_alpha <- DIM_MAX * shade
    if (dim_alpha > 0.002) {
        rect(xlim[1], ylim[1], xlim[2], ylim[2],
             col = rgb(0.07, 0.07, 0.10, dim_alpha), border = NA)
    }
}

# -----------------------------------------------------------------------------
# Information corners: year, global emissions, legend, and data source
# -----------------------------------------------------------------------------

# Globe half-width as a function of vertical distance from the equator,
# measured in projection units (the Equal Earth outline is symmetric).
make_globe_halfwidth <- function() {
    lat <- seq(0, 90, length.out = 901)
    edge <- st_sfc(st_linestring(cbind(180, lat)), crs = 4326) |>
        st_transform("+proj=eqearth")
    xy <- st_coordinates(edge)[, 1:2, drop = FALSE]
    approxfun(xy[, 2] - mean(GEO_YLIM), xy[, 1] - mean(GEO_XLIM), rule = 2)
}

# Annual global emissions (OWID "World" row, in Mt). Any missing years
# fall back to the sum of emissions from mapped countries.
read_world_co2 <- function(fallback) {
    raw <- read_csv(
        INPUT_CO2, show_col_types = FALSE,
        col_select = c(country, year, co2)
    ) |>
        filter(country == "World", year >= YEAR_START, year <= YEAR_END)
    v <- raw$co2[match(YEAR_START:YEAR_END, raw$year)]
    bad <- !is.finite(v) | v < 0
    if (any(bad)) {
        message(
            "World emissions are missing for the following years: ",
            paste((YEAR_START:YEAR_END)[bad], collapse = ", "),
            ". Using the sum of emissions from mapped countries."
        )
        v[bad] <- fallback[bad]
    }
    v
}

# Calculate text positions and sizes once. Each text block is made as large as
# possible while remaining in its corner, at least CORNER_GAP_PX from the
# globe outline and one margin-width away from the video edges.
# Measure text using the same graphics device as the final render, then fit each label into its corner.
compute_layout <- function(xlim, ylim, world_co2) {
    ppx <- diff(xlim) / W                                  # map units per pixel
    mu  <- M_PX * ppx
    gap <- CORNER_GAP_PX * (W / REFERENCE_WIDTH) * ppx
    A   <- diff(xlim) / 2 - mu                             # globe half-width
    hh  <- diff(ylim) / 2 - mu                             # globe half-height
    xl <- xlim[1] + mu; xr <- xlim[2] - mu
    yb <- ylim[1] + mu; yt <- ylim[2] - mu
    halfwidth <- make_globe_halfwidth()

    # A w x h block anchored to a corner is clear if its row nearest to the
    # equator stays outside the globe (the outline is monotonic).
    fits <- function(w, h) {
        d <- hh - h
        if (d <= 0) return(FALSE)
        halfwidth(d) + gap + w <= A
    }
    fit_scale <- function(wf, hf, hi) {
        lo <- 0
        for (i in seq_len(50L)) {
            mid <- (lo + hi) / 2
            if (fits(wf(mid), hf(mid))) lo <- mid else hi <- mid
        }
        lo
    }
    fit_linear <- function(w1, h1) {
        fit_scale(function(c) c * w1, function(c) c * h1, min(A / w1, hh / h1))
    }

    tmp <- tempfile(fileext = ".png")
    ragg::agg_png(tmp, width = W, height = H, res = 96)
    on.exit({ dev.off(); unlink(tmp) }, add = TRUE)
    par(mar = rep(0, 4), oma = rep(0, 4))
    plot.new()
    plot.window(xlim, ylim, xaxs = "i", yaxs = "i", asp = 1)
    sw <- function(s, cex = 1, font = 1) {
        strwidth(s, units = "user", cex = cex, font = font, family = FONT_FAMILY)
    }
    sh <- function(cex = 1, font = 1) {
        strheight("H", units = "user", cex = cex, font = font, family = FONT_FAMILY)
    }

    year_labels  <- as.character(YEAR_START:YEAR_END)
    value_labels <- formatC(
        round(world_co2), format = "d", big.mark = NUM_BIG_MARK,
        decimal.mark = if (identical(NUM_BIG_MARK, ",")) "." else ","
    )
    hC1 <- sh(1)                     # uppercase letter height at cex = 1

    # Top left: year (as large as possible).
    y_w1 <- max(sw(year_labels, 1, 2))
    y_h1 <- sh(1, 2)
    c_year <- fit_linear(y_w1, y_h1)

    # Small text (legend and source) uses a shared font size.
    icon_w1 <- 1.35 * hC1; icon_gap1 <- 0.55 * hC1
    desc1 <- 0.35 * hC1; step1 <- 2.1 * hC1; step_s1 <- 1.75 * hC1
    n_src <- length(LABEL_SOURCE)
    # Size shared by the source and the "Annual Global Emissions" label (unchanged logic).
    c_leg_old <- fit_linear(
        icon_w1 + icon_gap1 + max(sw(c(sprintf("%g Mt CO\u2082", K), LABEL_LEG_AUDIO))),
        desc1 + step1 + hC1
    )
    c_src <- fit_linear(max(sw(LABEL_SOURCE)), desc1 + (n_src - 1L) * step_s1 + hC1)
    c_small <- min(c_leg_old, c_src)

    # Legend, from the bottom up (offsets in units of c * hC1):
    # ocean row, land row (both smaller), then dot row, then audio row at the top.
    t_rel <- LEGEND_SMALL_REL
    off_ocean <- desc1
    off_land  <- off_ocean + 1.8 * t_rel * hC1
    off_dot   <- off_land + 1.9 * hC1   # dot row sits close to the two rows below
    off_audio <- off_dot + 3.0 * hC1    # more air between the audio row and the dot row
    leg_w1 <- icon_w1 + icon_gap1 + max(
        sw(c(LABEL_LEG_AUDIO, LABEL_LEG_DOT)),
        sw(c(LABEL_LEG_LAND, LABEL_LEG_OCEAN), t_rel)
    )
    c_leg <- min(c_small, fit_linear(leg_w1, off_audio + hC1))

    # Top right: large value, smaller unit, and the label below.
    UNIT_REL <- 0.42
    v_w1 <- max(sw(value_labels, 1, 2))
    v_h1 <- sh(1, 2)
    u_w1 <- sw(LABEL_UNIT, UNIT_REL)
    g1 <- 0.30 * sw("0", 1, 2)
    vgap1 <- 0.45 * v_h1
    n_w <- sw(LABEL_NAME, c_small)
    n_h <- sh(c_small)
    c_tr <- min(
        fit_scale(
            function(c) max(c * (v_w1 + g1 + u_w1), n_w),
            function(c) c * (v_h1 + vgap1) + n_h,
            min(A / (v_w1 + g1 + u_w1), hh / (v_h1 + vgap1))
        ),
        0.6 * c_year
    )

    px_cap <- function(cex, font = 1) round(sh(cex, font) / ppx, 1)
    message(sprintf(
        "Corner layout: %d px margin; year digits %.1f px high, value %.1f px, small text %.1f px.",
        M_PX, px_cap(c_year, 2), px_cap(c_tr, 2), px_cap(c_small)
    ))

    vbase <- yt - c_tr * v_h1
    list(
        ppx = ppx,
        year_label = year_labels,
        value_label = value_labels,
        year = list(x = xl, y = yt - c_year * y_h1, cex = c_year),
        value = list(
            x_unit = xr, x_value = xr - c_tr * (u_w1 + g1), y = vbase,
            cex = c_tr, unit_cex = UNIT_REL * c_tr
        ),
        name = list(x = xr, y = vbase - c_tr * vgap1 - n_h, cex = c_small),
        legend = list(
            cex = c_leg, u = c_leg * hC1,
            cex_t = c_leg * t_rel, u_t = c_leg * t_rel * hC1,
            icon_x = xl + 0.5 * c_leg * icon_w1,
            text_x = xl + c_leg * (icon_w1 + icon_gap1),
            y_audio = yb + c_leg * off_audio, y_dot = yb + c_leg * off_dot,
            y_land = yb + c_leg * off_land, y_ocean = yb + c_leg * off_ocean
        ),
        source = list(
            cex = c_small, x = xr,
            y = yb + c_small * (desc1 + (n_src - seq_len(n_src)) * step_s1),
            text = LABEL_SOURCE
        )
    )
}

# Text color: dark while the background is bright; if the dark overlay
# (DIM_MAX) makes the background darker than mid-gray, text gradually switches to a light color.
ink_color <- function(shade) {
    dim_alpha <- DIM_MAX * shade
    lum <- 0.95 * (1 - dim_alpha) + 0.07 * dim_alpha
    t <- min(1, max(0, (0.46 - lum) / 0.10))
    c(0.04, 0.04, 0.06) * (1 - t) + c(0.96, 0.96, 0.94) * t
}

# Audio symbol drawn with polygons (no font dependency).
draw_speaker <- function(cx, cy, u, lwd, col) {
    px <- c(-0.60, -0.30, 0.05, 0.05, -0.30, -0.60)
    py <- c(-0.18, -0.18, -0.50, 0.50, 0.18, 0.18)
    polygon(cx + px * u, cy + py * u, col = col, border = NA)
    a <- seq(-0.7, 0.7, length.out = 16)
    for (r in c(0.30, 0.55)) {
        lines(cx + (0.05 + r * cos(a)) * u, cy + r * sin(a) * u,
              col = col, lwd = lwd, lend = "round")
    }
}

# Border symbol: irregular landmass outline with a dot inside (within the allowance)
# or beside it (excess, sent outside the borders). Same outline in both rows.
draw_border_icon <- function(cx, cy, u, dot_inside, lwd, col, dot_cex) {
    bx <- c(-0.90, -0.75, -0.45, -0.10, 0.15, 0.33, 0.20, 0.30, 0.00, -0.30, -0.55, -0.85)
    by <- c(-0.10,  0.30,  0.50,  0.35, 0.48, 0.15, -0.15, -0.40, -0.52, -0.35, -0.50, -0.38)
    polygon(cx + bx * u, cy + by * u, col = NA, border = col, lwd = lwd)
    dx <- if (dot_inside) -0.35 else 0.78
    dy <- if (dot_inside) 0.00 else -0.05
    points(cx + dx * u, cy + dy * u, pch = 16, cex = dot_cex, col = col)
}

draw_corner_info <- function(tt, shade, L) {
    k <- min(NY, max(1L, as.integer(floor(tt / YEAR_SEC)) + 1L))
    ink <- ink_color(shade)
    col <- rgb(ink[1], ink[2], ink[3], TEXT_ALPHA)
    txt <- function(x, y, s, cex, adj_x, font = 1) {
        text(x, y, s, adj = c(adj_x, 0), cex = cex, font = font,
             family = FONT_FAMILY, col = col)
    }

    # Top left: year.
    txt(L$year$x, L$year$y, L$year_label[k], L$year$cex, 0, font = 2)

    # Top right: global emissions for the year.
    txt(L$value$x_value, L$value$y, L$value_label[k], L$value$cex, 1, font = 2)
    txt(L$value$x_unit, L$value$y, LABEL_UNIT, L$value$unit_cex, 1)
    txt(L$name$x, L$name$y, LABEL_NAME, L$name$cex, 1)

    # Bottom left: legend, top to bottom:
    # audio click, map dot, then (smaller) inside borders = fair share, outside = excess.
    lg <- L$legend
    draw_speaker(lg$icon_x, lg$y_audio + lg$u / 2, lg$u,
                 max(1, 0.12 * lg$u / L$ppx), col)
    txt(lg$text_x, lg$y_audio, LABEL_LEG_AUDIO, lg$cex, 0)

    points(lg$icon_x, lg$y_dot + lg$u / 2, pch = 16, cex = POINT_CEX,
           col = rgb(0.04, 0.04, 0.06, 0.62))
    txt(lg$text_x, lg$y_dot, LABEL_LEG_DOT, lg$cex, 0)

    draw_border_icon(lg$icon_x, lg$y_land + lg$u_t / 2, lg$u_t, TRUE,
                     max(0.8, 0.10 * lg$u_t / L$ppx), col, 0.45 * POINT_CEX)
    txt(lg$text_x, lg$y_land, LABEL_LEG_LAND, lg$cex_t, 0)

    draw_border_icon(lg$icon_x, lg$y_ocean + lg$u_t / 2, lg$u_t, FALSE,
                     max(0.8, 0.10 * lg$u_t / L$ppx), col, 0.45 * POINT_CEX)
    txt(lg$text_x, lg$y_ocean, LABEL_LEG_OCEAN, lg$cex_t, 0)

    # Bottom right: data source.
    sr <- L$source
    for (i in seq_along(sr$text)) txt(sr$x, sr$y[i], sr$text[i], sr$cex, 1)
}

# Render one timestamp: age active dots, animate excess dots into the ocean, then add labels and fades.
render_one_frame <- function(f, bg, dots, mask, xlim, ylim, light_fn, layout) {
    final_file <- file.path(FRAME_DIR, sprintf("f%05d.png", f))
    tmp_file <- tempfile(
        pattern = sprintf(".f%05d-", f),
        tmpdir = FRAME_DIR,
        fileext = ".png"
    )
    on.exit(if (file.exists(tmp_file)) unlink(tmp_file), add = TRUE)

    tb <- dots$tb
    kd <- dots$kind
    X0 <- dots$x0
    Y0v <- dots$y0
    X1 <- dots$x1
    Y1v <- dots$y1
    VX <- dots$vx
    VY <- dots$vy

    tt <- (f - 1) / FPS
    draw_canvas(tmp_file, "black", xlim, ylim, function() {
        rasterImage(bg, xlim[1], ylim[1], xlim[2], ylim[2], interpolate = TRUE)
        shade <- light_fn(tt)
        draw_light(shade, xlim, ylim)

        hi <- findInterval(tt, tb)
        lo <- findInterval(tt - LIFE, tb) + 1L
        if (hi >= lo) {
            i <- lo:hi
            age <- tt - tb[i]
            da <- pmax(0, age - FLIGHT)
            x <- X1[i] + VX[i] * da
            y <- Y1v[i] + VY[i] * da

            flying <- which(kd[i] == 1L & age < FLIGHT)
            if (length(flying)) {
                easing <- 1 - (1 - age[flying] / FLIGHT)^3
                x[flying] <- X0[i][flying] + (X1[i][flying] - X0[i][flying]) * easing
                y[flying] <- Y0v[i][flying] + (Y1v[i][flying] - Y0v[i][flying]) * easing
            }

            alpha <- 0.62 * pmin(1, age / FADEIN) * pmin(1, (LIFE - age) / FADE)
            alpha <- pmax(0, alpha)

            # The mask has exactly the same resolution as the current frame.
            ci <- floor((x - xlim[1]) / diff(xlim) * W) + 1L
            ri <- floor((ylim[2] - y) / diff(ylim) * H) + 1L
            inside_canvas <- ci >= 1L & ci <= W & ri >= 1L & ri <= H
            visible <- rep(FALSE, length(inside_canvas))
            if (any(inside_canvas)) {
                visible[inside_canvas] <- mask[cbind(ri[inside_canvas], ci[inside_canvas])] < 0.9
            }

            if (any(visible)) {
                points(
                    x[visible], y[visible],
                    pch = 16,
                    cex = POINT_CEX,
                    col = rgb(0.04, 0.04, 0.06, alpha[visible])
                )
            }
        }

        draw_corner_info(tt, shade, layout)

        fade_to_black <- min(1, max(0, (tt - (T_END - FADE_END)) / FADE_END))
        if (fade_to_black > 0) {
            rect(
                xlim[1], ylim[1], xlim[2], ylim[2],
                col = rgb(0, 0, 0, fade_to_black), border = NA
            )
        }
    })

    if (!is_valid_png(tmp_file, W, H)) {
        stop("Invalid temporary frame: ", tmp_file, call. = FALSE)
    }
    if (file.exists(final_file)) unlink(final_file)
    if (!file.rename(tmp_file, final_file)) {
        stop("Error saving frame ", f, call. = FALSE)
    }
    invisible(final_file)
}

frame_paths <- function() file.path(FRAME_DIR, sprintf("f%05d.png", seq_len(NFR)))

render_frames <- function(prepared, signature, bg, mask, layout) {
    dir.create(FRAME_DIR, showWarnings = FALSE, recursive = TRUE)
    manifest_file <- file.path(FRAME_DIR, "_manifest.rds")
    expected_manifest <- list(
        signature = signature,
        nfr = NFR,
        width = W,
        height = H,
        fps = FPS
    )

    manifest <- read_rds_or_null(manifest_file)

    if (!identical(manifest, expected_manifest)) {
        old_frames <- list.files(FRAME_DIR, pattern = "^f[0-9]+\\.png$", full.names = TRUE)
        old_temps <- list.files(FRAME_DIR, pattern = "^\\.f[0-9]+-.*\\.png$", full.names = TRUE)
        if (length(old_frames)) unlink(old_frames)
        if (length(old_temps)) unlink(old_temps)
        if (file.exists(VIDEO_FILE)) unlink(VIDEO_FILE)
        if (file.exists(VIDEO_TMP)) unlink(VIDEO_TMP)
        atomic_save_rds(expected_manifest, manifest_file)
    }

    # Remove only temporary files left behind by interrupted runs.
    old_temps <- list.files(FRAME_DIR, pattern = "^\\.f[0-9]+-.*\\.png$", full.names = TRUE)
    if (length(old_temps)) unlink(old_temps)

    paths <- frame_paths()
    all_frame_files <- list.files(FRAME_DIR, pattern = "^f[0-9]+\\.png$", full.names = TRUE)
    extra_frames <- setdiff(all_frame_files, paths)
    if (length(extra_frames)) unlink(extra_frames)

    valid <- vapply(paths, is_valid_png, logical(1), width = W, height = H)
    missing <- which(!valid)
    if (!length(missing)) {
        message("Frames: all ", NFR, " frames are already ready.")
        return(invisible(NULL))
    }

    message(sprintf(
        "Frames to generate: %d of %d (output %dx%d, background aspect %.5f, %.3g fps).",
        length(missing), NFR, W, H, BG_ASPECT, FPS
    ))

    progress <- utils::txtProgressBar(min = 0, max = NFR, initial = sum(valid), style = 3)
    on.exit(close(progress), add = TRUE)
    completed <- sum(valid)
    batches <- split(missing, ceiling(seq_along(missing) / opts$batch_size))

    light_fn <- make_light_fn(prepared$CO2)

    for (batch in batches) {
        for (f in batch) {
            render_one_frame(f, bg, prepared$dots, mask, prepared$XLIM, prepared$YLIM, light_fn, layout)
            completed <- completed + 1L
        }
        utils::setTxtProgressBar(progress, completed)
    }

    valid_after <- vapply(paths, is_valid_png, logical(1), width = W, height = H)
    if (!all(valid_after)) {
        stop(
            "Rendering incomplete: ", sum(!valid_after),
            " frames are missing. Run the same command again to resume.",
            call. = FALSE
        )
    }
    cat("\nFrames completed: ", NFR, "\n", sep = "")
    invisible(NULL)
}


# -----------------------------------------------------------------------------
# 8. Audio: Geiger counter, one click for every KAUD Mt of emissions
# -----------------------------------------------------------------------------

write_wav <- function(left, right, path, sample_rate) {
    n <- length(left)
    interleaved <- as.integer(round(as.vector(rbind(left, right)) * 32767))
    tmp <- tempfile(pattern = ".wav-", tmpdir = dirname(path), fileext = ".wav")
    con <- file(tmp, "wb")
    connection_open <- TRUE
    on.exit({
        if (connection_open) close(con)
        if (file.exists(tmp)) unlink(tmp)
    }, add = TRUE)

    # Header PCM WAV stereo 16 bit, little-endian.
    writeChar("RIFF", con, 4L, eos = NULL)
    writeBin(as.integer(36 + 4 * n), con, size = 4L, endian = "little")
    writeChar("WAVEfmt ", con, 8L, eos = NULL)
    writeBin(16L, con, size = 4L, endian = "little")
    writeBin(c(1L, 2L), con, size = 2L, endian = "little")
    writeBin(c(as.integer(sample_rate), as.integer(sample_rate * 4)),
             con, size = 4L, endian = "little")
    writeBin(c(4L, 16L), con, size = 2L, endian = "little")
    writeChar("data", con, 4L, eos = NULL)
    writeBin(as.integer(4 * n), con, size = 4L, endian = "little")
    writeBin(interleaved, con, size = 2L, endian = "little")

    close(con)
    connection_open <- FALSE
    if (file.exists(path)) unlink(path)
    if (!file.rename(tmp, path)) stop("Unable to save ", path, call. = FALSE)
    invisible(path)
}

# Build the stereo Geiger-counter soundtrack from the same annual CO2 series used by the visuals.
create_audio <- function(prepared) {
    set.seed(SEED)
    message("Generating audio (Geiger counter)...")

    n      <- as.integer(ceiling(RENDER_DURATION * SR))
    n_full <- as.integer(ceiling(FULL_DURATION * SR))

    # --- Sound parameters (adjustable) ----------------------------------------
    RANDOM_PCT  <- 5      # randomness in %: 0 = exact mapping; recommended 0-10
    DEPTH       <- 0.35   # low frequencies reintroduced into clicks (0 = original sound)
    CLICK_LEVEL <- 0.55   # click level before clipping
    DRIVE       <- 1.6    # how strongly dense sections are compressed
    BED_LEVEL   <- 0.12   # low rumble that follows emissions (0 = off)
    HISS_LEVEL  <- 0.015  # electronic hiss (0 = off)
    N_TPL       <- 32L    # number of different synthetic "tubes"
    TPL_LEN     <- as.integer(round(360 * SR / 22050))   # ~16 ms: kept constant as SR changes
    TPL_FADE    <- as.integer(round(50 * SR / 22050))    # click fade-out

    p <- max(0, RANDOM_PCT) / 100

    # --- Events: SAME random sequence as in the previous version --------------
    ev <- which(prepared$CO2 > 0, arr.ind = TRUE)
    nn <- rpois(nrow(ev), prepared$CO2[ev] / KAUD)

    all_dots <- data.frame(
        x0 = prepared$CX[rep(ev[, 1], nn)],
        tb = (rep(ev[, 2], nn) - 1 + runif(sum(nn))) * YEAR_SEC
    )
    N_all <- nrow(all_dots)

    # --- Click bank: crackle + damped resonance -------------------------------
    make_click <- function(freq, tau_ring, tau_crack, crack_mix) {
        t     <- (0:(TPL_LEN - 1L)) / SR
        ring  <- sin(2 * pi * freq * t + runif(1, 0, 2 * pi)) * exp(-t / tau_ring)
        crack <- rnorm(TPL_LEN) * exp(-t / tau_crack)
        x <- (1 - crack_mix) * ring + crack_mix * crack
        hp <- c(diff(x), 0)                         # high-pass filter, as in the original
        x  <- hp / max(abs(hp)) + DEPTH * x / max(abs(x))   # + a little body
        x  <- x - mean(x)
        x  <- x * c(rep(1, TPL_LEN - TPL_FADE), seq(1, 0, length.out = TPL_FADE))
        x / max(abs(x))
    }
    tpl_freq  <- exp(runif(N_TPL, log(1100), log(3600)))
    tpl_ring  <- runif(N_TPL, 0.0008, 0.0028)
    tpl_crack <- runif(N_TPL, 0.00015, 0.0005)
    tpl_mix   <- runif(N_TPL, 0.35, 0.75)
    templates <- vapply(
        seq_len(N_TPL),
        function(i) make_click(tpl_freq[i], tpl_ring[i], tpl_crack[i], tpl_mix[i]),
        numeric(TPL_LEN)
    )

    draw_gain <- function(m) pmin(3, pmax(0.12, exp(rnorm(m, mean = -0.15, sd = 0.6))))
    ev_tpl  <- sample.int(N_TPL, N_all, replace = TRUE)
    ev_gain <- draw_gain(N_all)

    # Background bed: generated for the full duration and then trimmed.
    make_rumble <- function() {
        x <- rnorm(n_full)
        a <- exp(-2 * pi * 115 / SR)            # low-pass filter at ~115 Hz, applied twice
        for (i in 1:2) x <- as.numeric(stats::filter(x, a, method = "recursive"))
        x / sd(x)
    }
    make_hiss <- function() {
        x <- c(0, diff(rnorm(n_full)))
        x / sd(x)
    }
    rumble_l <- make_rumble(); rumble_r <- make_rumble()
    hiss_l   <- make_hiss();   hiss_r   <- make_hiss()

    # --- Randomness (optional): generated last and kept within the same year ---
    # Half of the quota is removed, and an equivalent number of clicks is added
    # near existing clicks: same year, same stereo position.
    ev_all <- data.frame(x0 = all_dots$x0, tb = all_dots$tb, tpl = ev_tpl, gain = ev_gain)
    if (p > 0 && N_all > 0L) {
        drop   <- runif(N_all) < p / 2
        ev_all <- ev_all[!drop, , drop = FALSE]
        n_ex   <- rpois(1, N_all * p / 2)
        if (n_ex > 0L && nrow(ev_all) > 0L) {
            parent <- sample.int(nrow(ev_all), n_ex, replace = TRUE)
            yr     <- floor(ev_all$tb[parent] / YEAR_SEC)
            tb_new <- ev_all$tb[parent] + rnorm(n_ex, sd = 0.06 * YEAR_SEC)
            tb_new <- pmin((yr + 1) * YEAR_SEC - 1e-6, pmax(yr * YEAR_SEC, tb_new))
            ev_all <- rbind(ev_all, data.frame(
                x0   = ev_all$x0[parent],
                tb   = tb_new,
                tpl  = sample.int(N_TPL, n_ex, replace = TRUE),
                gain = draw_gain(n_ex)
            ))
        }
    }

    # --- Trim to preview duration ---------------------------------------------
    ev_all <- ev_all[ev_all$tb < RENDER_DURATION, , drop = FALSE]
    pan <- pmin(1, pmax(-1, ((ev_all$x0 - prepared$XLIM[1]) / diff(prepared$XLIM) - 0.5) * 2))
    pos <- floor(ev_all$tb * SR) + 1L
    gl  <- ev_all$gain * sqrt((1 - pan) / 2)
    gr  <- ev_all$gain * sqrt((1 + pan) / 2)

    # --- Sum clicks into the two channels -------------------------------------
    left <- right <- numeric(n + TPL_LEN + 1L)
    for (k in seq_along(pos)) {
        ix <- pos[k] + 0:(TPL_LEN - 1L)
        w  <- templates[, ev_all$tpl[k]]
        left[ix]  <- left[ix]  + w * gl[k]
        right[ix] <- right[ix] + w * gr[k]
    }
    left  <- left[seq_len(n)]
    right <- right[seq_len(n)]

    # Early reflections (as in the first version).
    shift <- function(x, d) c(numeric(d), x[seq_len(length(x) - d)])
    d <- function(sec) as.integer(round(sec * SR))
    left  <- left  + 0.22 * shift(left,  d(0.0071)) + 0.10 * shift(left,  d(0.0139))
    right <- right + 0.22 * shift(right, d(0.0083)) + 0.10 * shift(right, d(0.0157))

    # --- Background bed: follows total annual emissions -----------------------
    t_full <- (seq_len(n_full) - 1) / SR
    tot    <- colSums(prepared$CO2)
    env    <- approx(
        x = (seq_len(NY) - 0.5) * YEAR_SEC,
        y = (tot / max(tot))^0.6,
        xout = t_full, rule = 2
    )$y
    env <- env * pmin(1, t_full / 0.05)                                   # attack
    env <- env * ifelse(t_full > T_END,
                        0.5 * (1 + cos(pi * pmin(1, (t_full - T_END) / HOLD))),
                        1)                                                # tail during HOLD
    bed_l <- (env * (BED_LEVEL * rumble_l + HISS_LEVEL * hiss_l))[seq_len(n)]
    bed_r <- (env * (BED_LEVEL * rumble_r + HISS_LEVEL * hiss_r))[seq_len(n)]

    # --- Mix, soft clipping, and normalization --------------------------------
    left  <- tanh(DRIVE * (CLICK_LEVEL * left  + bed_l))
    right <- tanh(DRIVE * (CLICK_LEVEL * right + bed_r))
    peak  <- max(abs(c(left, right)))
    if (peak > 0) {
        left  <- left  / peak * 0.85
        right <- right / peak * 0.85
    }

    message(sprintf(
        "Clicks in render: %d (mapped: %d, randomness %.1f%%).",
        nrow(ev_all), sum(all_dots$tb < RENDER_DURATION), RANDOM_PCT
    ))

    write_wav(left, right, AUDIO_FILE, SR)
    message("Audio complete: ", AUDIO_FILE)
}


# -----------------------------------------------------------------------------
# 9. Final video
# -----------------------------------------------------------------------------

assemble_video <- function() {
    paths <- frame_paths()
    valid <- vapply(paths, is_valid_png, logical(1), width = W, height = H)
    if (!all(valid)) {
        stop(
            "Cannot create the video: ", sum(!valid),
            " frames are missing. Run the script again to complete rendering.",
            call. = FALSE
        )
    }
    if (!file.exists(AUDIO_FILE)) stop("Audio file not found: ", AUDIO_FILE, call. = FALSE)

    message("Assembling MP4 with ffmpeg...")
    if (file.exists(VIDEO_TMP)) unlink(VIDEO_TMP)

    args <- c(
        "-y", "-loglevel", "error",
        "-framerate", format(FPS, scientific = FALSE, trim = TRUE, digits = 12),
        "-start_number", "1",
        "-i", file.path(FRAME_DIR, "f%05d.png"),
        "-i", AUDIO_FILE,
        "-c:v", VIDEO_ENCODER,
        VIDEO_ENCODER_ARGS,
        VIDEO_CODEC_TAG,
        "-pix_fmt", "yuv420p",
        "-c:a", "aac",
        "-ar", "48000",
        "-b:a", AUDIO_BITRATE,
        "-shortest",
        "-t", format(RENDER_DURATION, scientific = FALSE, trim = TRUE, digits = 12),
        VIDEO_TMP
    )

    status <- system2(FFMPEG, args = args)
    if (!identical(as.integer(status)[1], 0L) || !file.exists(VIDEO_TMP)) {
        stop("ffmpeg failed to create the video.", call. = FALSE)
    }

    if (file.exists(VIDEO_FILE)) unlink(VIDEO_FILE)
    if (!file.rename(VIDEO_TMP, VIDEO_FILE)) {
        stop("Unable to finalize ", VIDEO_FILE, call. = FALSE)
    }
    message("Video complete: ", VIDEO_FILE)
}


# -----------------------------------------------------------------------------
# 10. Run the complete pipeline
# -----------------------------------------------------------------------------

# Orchestrate cache validation, background creation, frame rendering, audio, and final encoding.
run_pipeline <- function() {
    reset_dir <- function(path) {
        unlink(path, recursive = TRUE, force = TRUE)
        dir.create(path, showWarnings = FALSE, recursive = TRUE)
    }

    dir.create("data", showWarnings = FALSE, recursive = TRUE)
    if (opts$rebuild) {
        message("Full rebuild requested (--rebuild).")
        unlink(DATA_CACHE)
        reset_dir(FRAME_DIR)
        reset_dir(OUTPUT_DIR)
    } else {
        dir.create(FRAME_DIR, showWarnings = FALSE, recursive = TRUE)
        dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
    }

    data_signature <- make_data_signature()
    prepared_cache <- read_rds_or_null(DATA_CACHE)

    cache_ok <- !is.null(prepared_cache) &&
        identical(prepared_cache$signature, data_signature) &&
        all(c("dots", "CO2", "CX", "XLIM", "YLIM", "WORLD", "GLOBE") %in% names(prepared_cache))

    if (!cache_ok) {
        if (!is.null(prepared_cache)) rm(prepared_cache)
        message("Data cache is missing or incompatible; rebuilding data and coordinates.")
        if (file.exists(DATA_CACHE)) unlink(DATA_CACHE)
        if (!opts$rebuild) reset_dir(FRAME_DIR)
        prepared <- prepare_data(data_signature)
    } else {
        prepared <- prepared_cache
        rm(prepared_cache)
        message("Data cache is valid; reusing the same dots and coordinates.")
    }

    # Events and coordinates remain those stored in the cache; only the geographic viewport
    # is adjusted to match the exact aspect ratio of the output PNG (W x H).
    prepared$XLIM <- SCENE_XLIM
    prepared$YLIM <- SCENE_YLIM

    background_signature <- make_background_signature()
    background_manifest <- read_rds_or_null(BG_MANIFEST_FILE)
    background_ok <- identical(background_manifest, background_signature) &&
        is_valid_png(BG_FILE, W, H) &&
        is_valid_png(MASK_FILE, W, H)

    if (!background_ok) {
        prepare_backgrounds(prepared)
        atomic_save_rds(background_signature, BG_MANIFEST_FILE)
    }

    # The background and mask are loaded once, not once per frame.
    bg <- readPNG(BG_FILE)
    mask_image <- readPNG(MASK_FILE)
    mask <- if (length(dim(mask_image)) == 3L) mask_image[, , 1] else mask_image
    rm(mask_image)

    frame_signature <- make_frame_signature(data_signature, background_signature)
    world_co2 <- read_world_co2(colSums(prepared$CO2))
    layout <- compute_layout(prepared$XLIM, prepared$YLIM, world_co2)
    render_frames(prepared, frame_signature, bg, mask, layout)
    rm(bg, mask)

    # The CO2 matrix and centroids are still needed for audio; the dots are not.
    prepared$dots <- NULL
    prepared$WORLD <- NULL
    prepared$GLOBE <- NULL
    invisible(gc())

    create_audio(prepared)
    assemble_video()

    cat("\nProcess complete. File created: ", VIDEO_FILE, "\n", sep = "")
}

if (sys.nframe() == 0L) run_pipeline()
