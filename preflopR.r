# =============================================================================
# Poker Preflop Range Charts
# Generates raise/fold charts by position and table size (2-9 players)
# =============================================================================
# Required packages: ggplot2, dplyr, gridExtra (optional for multi-chart output)
# Install if needed:
#   install.packages(c("ggplot2", "dplyr", "gridExtra"))
# =============================================================================

library(tidyverse)

# -----------------------------------------------------------------------------
# 1. CARD RANKS & HAND GRID SETUP
# -----------------------------------------------------------------------------

RANKS <- c("A", "K", "Q", "J", "T", "9", "8", "7", "6", "5", "4", "3", "2")

# Build the 13x13 hand matrix.
# Upper triangle  = suited (e.g. AKs), lower triangle = offsuit (e.g. AKo),
# diagonal        = pairs (e.g. AA)
build_hand_grid <- function() {
  grid <- expand.grid(col = RANKS, row = RANKS, stringsAsFactors = FALSE)
  grid$col <- factor(grid$col, levels = RANKS)
  grid$row <- factor(grid$row, levels = RANKS)
  
  col_idx <- as.integer(grid$col)
  row_idx <- as.integer(grid$row)
  
  grid$hand <- ifelse(
    col_idx == row_idx,
    paste0(grid$col, grid$row),
    ifelse(
      col_idx < row_idx,                  
      paste0(grid$col, grid$row, "o"),
      paste0(grid$row, grid$col, "s")
    )
  )
  grid
}

# -----------------------------------------------------------------------------
# 2. RAISE RANGES
#    Encoded as character vectors of hand names.
#    Logic follows standard GTO / solver-derived open-raise ranges.
#    Tighter from early position, looser from late / heads-up.
# -----------------------------------------------------------------------------

# Helper: expand pairs down to a minimum rank
pairs_down_to <- function(min_rank) {
  # Strip doubled rank if accidentally passed "TT" instead of "T"
  if (nchar(min_rank) == 2 && substr(min_rank,1,1) == substr(min_rank,2,2)) {
    min_rank <- substr(min_rank, 1, 1)
  }
  idx <- which(RANKS == min_rank)
  paste0(RANKS[1:idx], RANKS[1:idx])
}

# Helper: suited connectors / broadway combos
suited <- function(...) paste0(..., "s")
offsuit <- function(...) paste0(..., "o")

# All suited hands between two ranks (high card fixed, kicker from rank down to min_k)
suited_from <- function(high, min_k) {
  high_idx <- which(RANKS == high)
  k_idx    <- which(RANKS == min_k)
  paste0(high, RANKS[(high_idx + 1):k_idx], "s")
}

offsuit_from <- function(high, min_k) {
  high_idx <- which(RANKS == high)
  k_idx    <- which(RANKS == min_k)
  paste0(high, RANKS[(high_idx + 1):k_idx], "o")
}

# ---- Range definitions per position / table size ----
# Key:  position names depend on players at the table (see get_positions())

RANGES <- list(
  
  # ---- 9-player (Full Ring) ------------------------------------------------
  "9_UTG" = c(
    pairs_down_to("TT"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"),
    offsuit("A","K"), offsuit("A","Q"),
    suited("K","Q"), suited("K","J"),
    suited("Q","J"), suited("Q","T"),
    suited("J","T"), suited("T","9")
  ),
  "9_UTG+1" = c(
    pairs_down_to("99"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"),
    suited("K","Q"), suited("K","J"), suited("K","T"),
    suited("Q","J"), suited("Q","T"),
    suited("J","T"), suited("T","9"), suited("9","8")
  ),
  "9_UTG+2" = c(
    pairs_down_to("88"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"),
    offsuit("K","Q"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"),
    suited("J","T"), suited("J","9"),
    suited("T","9"), suited("9","8"), suited("8","7")
  ),
  "9_MP" = c(
    pairs_down_to("77"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"),
    offsuit("K","Q"), offsuit("K","J"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"),
    offsuit("Q","J"),
    suited("J","T"), suited("J","9"), suited("J","8"),
    suited("T","9"), suited("T","8"),
    suited("9","8"), suited("8","7"), suited("7","6")
  ),
  "9_HJ" = c(
    pairs_down_to("66"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"),
    offsuit("Q","J"), offsuit("Q","T"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"),
    offsuit("J","T"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    suited("9","8"), suited("9","7"),
    suited("8","7"), suited("8","6"),
    suited("7","6"), suited("6","5")
  ),
  "9_CO" = c(
    pairs_down_to("55"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"), offsuit("K","9"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"), suited("Q","7"),
    offsuit("Q","J"), offsuit("Q","T"), offsuit("Q","9"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"),
    offsuit("J","T"), offsuit("J","9"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    offsuit("T","9"),
    suited("9","8"), suited("9","7"), suited("9","6"),
    suited("8","7"), suited("8","6"), suited("8","5"),
    suited("7","6"), suited("7","5"),
    suited("6","5"), suited("5","4")
  ),
  "9_BTN" = c(
    pairs_down_to("22"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"), offsuit("A","7"), offsuit("A","6"), offsuit("A","5"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"), suited("K","5"), suited("K","4"), suited("K","3"), suited("K","2"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"), offsuit("K","9"), offsuit("K","8"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"), suited("Q","7"), suited("Q","6"),
    offsuit("Q","J"), offsuit("Q","T"), offsuit("Q","9"), offsuit("Q","8"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"), suited("J","6"),
    offsuit("J","T"), offsuit("J","9"), offsuit("J","8"),
    suited("T","9"), suited("T","8"), suited("T","7"), suited("T","6"),
    offsuit("T","9"), offsuit("T","8"),
    suited("9","8"), suited("9","7"), suited("9","6"), suited("9","5"),
    offsuit("9","8"),
    suited("8","7"), suited("8","6"), suited("8","5"),
    suited("7","6"), suited("7","5"), suited("7","4"),
    suited("6","5"), suited("6","4"),
    suited("5","4"), suited("4","3")
  ),
  "9_SB" = c(
    pairs_down_to("22"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"), offsuit("A","7"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"), suited("K","5"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"), offsuit("K","9"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"), suited("Q","7"),
    offsuit("Q","J"), offsuit("Q","T"), offsuit("Q","9"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"),
    offsuit("J","T"), offsuit("J","9"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    offsuit("T","9"),
    suited("9","8"), suited("9","7"), suited("9","6"),
    suited("8","7"), suited("8","6"),
    suited("7","6"), suited("7","5"),
    suited("6","5"), suited("5","4")
  ),
  
  # ---- 6-player (6-max) ----------------------------------------------------
  "6_UTG" = c(
    pairs_down_to("77"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"),
    offsuit("K","Q"), offsuit("K","J"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"),
    offsuit("Q","J"),
    suited("J","T"), suited("J","9"),
    offsuit("J","T"),
    suited("T","9"), suited("T","8"),
    suited("9","8"), suited("8","7")
  ),
  "6_HJ" = c(
    pairs_down_to("66"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"),
    offsuit("Q","J"), offsuit("Q","T"),
    suited("J","T"), suited("J","9"), suited("J","8"),
    offsuit("J","T"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    suited("9","8"), suited("9","7"),
    suited("8","7"), suited("7","6"), suited("6","5")
  ),
  "6_CO" = c(
    pairs_down_to("55"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"), offsuit("K","9"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"), suited("Q","7"),
    offsuit("Q","J"), offsuit("Q","T"), offsuit("Q","9"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"),
    offsuit("J","T"), offsuit("J","9"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    offsuit("T","9"),
    suited("9","8"), suited("9","7"),
    suited("8","7"), suited("8","6"),
    suited("7","6"), suited("6","5"), suited("5","4")
  ),
  "6_BTN" = c(
    pairs_down_to("22"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"), offsuit("A","7"), offsuit("A","6"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"), suited("K","5"), suited("K","4"), suited("K","3"), suited("K","2"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"), offsuit("K","9"), offsuit("K","8"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"), suited("Q","7"), suited("Q","6"),
    offsuit("Q","J"), offsuit("Q","T"), offsuit("Q","9"), offsuit("Q","8"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"),
    offsuit("J","T"), offsuit("J","9"), offsuit("J","8"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    offsuit("T","9"), offsuit("T","8"),
    suited("9","8"), suited("9","7"), suited("9","6"),
    offsuit("9","8"),
    suited("8","7"), suited("8","6"), suited("8","5"),
    suited("7","6"), suited("7","5"),
    suited("6","5"), suited("5","4"), suited("4","3")
  ),
  "6_SB" = c(
    pairs_down_to("22"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"),
    offsuit("Q","J"), offsuit("Q","T"),
    suited("J","T"), suited("J","9"), suited("J","8"),
    offsuit("J","T"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    suited("9","8"), suited("9","7"),
    suited("8","7"), suited("7","6"), suited("6","5"), suited("5","4")
  ),
  
  # ---- 2-player (Heads Up) -------------------------------------------------
  "2_BTN" = c(
    pairs_down_to("22"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"), offsuit("A","7"), offsuit("A","6"), offsuit("A","5"), offsuit("A","4"), offsuit("A","3"), offsuit("A","2"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"), suited("K","5"), suited("K","4"), suited("K","3"), suited("K","2"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"), offsuit("K","9"), offsuit("K","8"), offsuit("K","7"), offsuit("K","6"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"), suited("Q","7"), suited("Q","6"), suited("Q","5"),
    offsuit("Q","J"), offsuit("Q","T"), offsuit("Q","9"), offsuit("Q","8"), offsuit("Q","7"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"), suited("J","6"),
    offsuit("J","T"), offsuit("J","9"), offsuit("J","8"),
    suited("T","9"), suited("T","8"), suited("T","7"), suited("T","6"),
    offsuit("T","9"), offsuit("T","8"),
    suited("9","8"), suited("9","7"), suited("9","6"), suited("9","5"),
    offsuit("9","8"), offsuit("9","7"),
    suited("8","7"), suited("8","6"), suited("8","5"),
    offsuit("8","7"),
    suited("7","6"), suited("7","5"), suited("7","4"),
    suited("6","5"), suited("6","4"),
    suited("5","4"), suited("5","3"),
    suited("4","3"), suited("3","2")
  ),
  "2_BB" = c(
    pairs_down_to("22"),
    suited("A","K"), suited("A","Q"), suited("A","J"), suited("A","T"), suited("A","9"), suited("A","8"), suited("A","7"), suited("A","6"), suited("A","5"), suited("A","4"), suited("A","3"), suited("A","2"),
    offsuit("A","K"), offsuit("A","Q"), offsuit("A","J"), offsuit("A","T"), offsuit("A","9"), offsuit("A","8"), offsuit("A","7"), offsuit("A","6"),
    suited("K","Q"), suited("K","J"), suited("K","T"), suited("K","9"), suited("K","8"), suited("K","7"), suited("K","6"), suited("K","5"),
    offsuit("K","Q"), offsuit("K","J"), offsuit("K","T"), offsuit("K","9"), offsuit("K","8"),
    suited("Q","J"), suited("Q","T"), suited("Q","9"), suited("Q","8"), suited("Q","7"),
    offsuit("Q","J"), offsuit("Q","T"), offsuit("Q","9"),
    suited("J","T"), suited("J","9"), suited("J","8"), suited("J","7"),
    offsuit("J","T"), offsuit("J","9"),
    suited("T","9"), suited("T","8"), suited("T","7"),
    offsuit("T","9"),
    suited("9","8"), suited("9","7"), suited("9","6"),
    suited("8","7"), suited("8","6"),
    suited("7","6"), suited("7","5"),
    suited("6","5"), suited("5","4")
  )
)

# -----------------------------------------------------------------------------
# 3. POSITION MAPS PER TABLE SIZE
# -----------------------------------------------------------------------------

get_positions <- function(n_players) {
  switch(as.character(n_players),
         "2" = c("BTN", "BB"),                                         # BTN = SB in HU
         "3" = c("BTN", "SB", "BB"),
         "4" = c("BTN", "CO", "SB", "BB"),
         "5" = c("BTN", "CO", "HJ", "SB", "BB"),
         "6" = c("BTN", "CO", "HJ", "UTG", "SB", "BB"),
         "7" = c("BTN", "CO", "HJ", "MP", "UTG", "SB", "BB"),
         "8" = c("BTN", "CO", "HJ", "MP", "UTG+1", "UTG", "SB", "BB"),
         "9" = c("BTN", "CO", "HJ", "MP", "UTG+2", "UTG+1", "UTG", "SB", "BB"),
         stop("Unsupported table size. Choose 2-9 players.")
  )
}

# Map a (n_players, position) to the best matching range key.
# Falls back along: exact -> 9-player -> broadest available
get_range_key <- function(n_players, position) {
  # Normalize some aliases
  pos <- gsub("UTG\\+1|UTG\\+2", "UTG+1", position)
  
  candidates <- c(
    paste0(n_players, "_", position),
    paste0(9, "_", position),
    paste0(6, "_", position)
  )
  for (k in candidates) {
    if (!is.null(RANGES[[k]])) return(k)
  }
  # Last resort: use 9_BTN (widest late position range)
  "9_BTN"
}

# -----------------------------------------------------------------------------
# 4. CHART BUILDER
# -----------------------------------------------------------------------------

#' Build a single poker range chart (ggplot object).
#'
#' @param n_players  Integer 2???9, number of players at the table.
#' @param position   Character, e.g. "BTN", "UTG", "CO", "SB", "BB".
#' @return A ggplot object.
build_range_chart <- function(n_players, position) {
  
  valid_positions <- get_positions(n_players)
  if (!position %in% valid_positions) {
    stop(sprintf("Position '%s' is not valid for a %d-player table.\nValid positions: %s",
                 position, n_players, paste(valid_positions, collapse = ", ")))
  }
  
  grid  <- build_hand_grid()
  rkey  <- get_range_key(n_players, position)
  range_hands <- RANGES[[rkey]]
  
  grid$action <- ifelse(grid$hand %in% range_hands, "Raise", "Fold")
  
  # Label: show hand name (e.g. "AKs", "72o", "AA")
  grid$label <- grid$hand
  
  # Colour palette: felt green raise, muted fold
  colours <- c("Raise" = "#2ecc71", "Fold" = "#2c3e50")
  
  # Diagonal (pairs) get a distinct border
  grid$is_pair <- (as.integer(grid$col) == as.integer(grid$row))
  
  ggplot(grid, aes(x = col, y = row, fill = action)) +
    geom_tile(colour = "black", linewidth = 0.25, aes(alpha = ifelse(is_pair, 1, 0.92))) +
    geom_text(aes(label = label), size = 2.1, fontface = "bold",
              colour = ifelse(grid$action == "Raise", "#1a4a2e", "#b0bec5")) +
    scale_fill_manual(values = colours, name = "Action") +
    scale_alpha_identity() +
    scale_x_discrete(position = "top") +
    scale_y_discrete(limits = rev(RANKS)) +
    labs(
      title    = sprintf("Preflop Range  |  %d-Handed  |  %s", n_players, position),
      subtitle = "Upper-right = Suited  |  Lower-left = Offsuit  |  Diagonal = Pairs",
      x = NULL,
      y = NULL,
      caption  = "Standard open-raise ranges (GTO-approximate). Green = Raise, Dark = Fold."
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title       = element_text(face = "bold", size = 14, hjust = 0.5,
                                      colour = "#ecf0f1"),
      plot.subtitle    = element_text(size = 8, hjust = 0.5, colour = "#95a5a6"),
      plot.caption     = element_text(size = 7, colour = "#7f8c8d"),
      plot.background  = element_rect(fill = "#1a252f", colour = NA),
      panel.background = element_rect(fill = "#1a252f", colour = NA),
      panel.grid       = element_blank(),
      axis.text        = element_text(face = "bold", size = 9, colour = "#ecf0f1"),
      legend.position  = "bottom",
      legend.title     = element_text(colour = "#ecf0f1", face = "bold"),
      legend.text      = element_text(colour = "#ecf0f1"),
      legend.background = element_rect(fill = "#1a252f", colour = NA),
      plot.margin      = margin(10, 10, 10, 10)
    )
}

# -----------------------------------------------------------------------------
# 5. CONVENIENCE WRAPPERS
# -----------------------------------------------------------------------------

#' Save a single chart to a PNG file.
#'
#' @param n_players  Integer 2???9.
#' @param position   Character position name.
#' @param filename   Output path (default: auto-generated).
#' @param width,height  Inches (default 8x8).
save_range_chart <- function(n_players, position,
                             filename = NULL,
                             width = 8, height = 8) {
  p <- build_range_chart(n_players, position)
  if (is.null(filename)) {
    filename <- sprintf("poker_range_%dp_%s.png", n_players, position)
  }
  ggsave(filename, plot = p, width = width, height = height, dpi = 150,
         bg = "#1a252f")
  message("Saved: ", filename)
  invisible(p)
}

#' Save charts for ALL positions at a given table size.
#'
#' @param n_players  Integer 2???9.
#' @param dir        Directory to save PNGs (default: current working dir).
save_all_positions <- function(n_players, dir = ".") {
  positions <- get_positions(n_players)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  for (pos in positions) {
    fname <- file.path(dir, sprintf("poker_range_%dp_%s.png", n_players, pos))
    save_range_chart(n_players, pos, filename = fname)
  }
  message(sprintf("Done! %d charts saved to '%s'", length(positions), dir))
}

#' Display a chart interactively (RStudio / R graphics device).
#'
#' @param n_players  Integer 2???9.
#' @param position   Character position name.
show_range_chart <- function(n_players, position) {
  p <- build_range_chart(n_players, position)
  print(p)
  invisible(p)
}

# -----------------------------------------------------------------------------
# 6. QUICK DEMO  (comment out if sourcing this file as a library)
# -----------------------------------------------------------------------------

# Uncomment any of the following to run:

# -- View a single chart interactively --
# show_range_chart(n_players = 6, position = "BTN")
# show_range_chart(n_players = 9, position = "UTG")
# show_range_chart(n_players = 2, position = "BTN")

# -- Save a single chart --
# save_range_chart(n_players = 6, position = "CO", filename = "6max_CO.png")

# -- Save every position for a 9-player table into a subfolder --
# save_all_positions(n_players = 9, dir = "charts_9handed")

# -- Save every position for a 6-max table --
# save_all_positions(n_players = 6, dir = "charts_6max")

# -- Loop over all table sizes --
# for (n in 2:9) save_all_positions(n_players = n, dir = sprintf("charts_%dp", n))

message("poker_range_charts.R loaded successfully.")
message("Usage examples:")
message("  show_range_chart(6, 'BTN')          # view in R graphics window")
message("  save_range_chart(9, 'UTG')          # save single PNG")
message("  save_all_positions(9, 'charts_9p')  # save all positions for 9-handed")