# =============================================================================
# Blast2GOViz
#
# File      : 000_constants.R
# Author    : Mohd Noor Mat Isa
# Purpose   : Package-wide constants and default configuration
#
# This file contains constants used throughout the package.
# Do not place functions in this file.
# =============================================================================

# -----------------------------------------------------------------------------
# Package information
# -----------------------------------------------------------------------------

.BLAST2GOVIZ_VERSION <- "0.1.0"

# -----------------------------------------------------------------------------
# Supported GO domains
# -----------------------------------------------------------------------------

GO_DOMAIN_LEVELS <- c(
  "BP",
  "MF",
  "CC"
)

GO_DOMAIN_NAMES <- c(
  BP = "Biological Process",
  MF = "Molecular Function",
  CC = "Cellular Component"
)

# -----------------------------------------------------------------------------
# Default colours
# -----------------------------------------------------------------------------

GO_DOMAIN_COLOURS <- c(
  BP = "#2E86DE",
  MF = "#E67E22",
  CC = "#27AE60"
)

# -----------------------------------------------------------------------------
# Required Blast2GO columns
# -----------------------------------------------------------------------------

REQUIRED_COLUMNS <- c(
  "SeqName",
  "Description",
  "Length",
  "GO IDs",
  "GO Names",
  "Enzyme Codes",
  "Enzyme Names",
  "InterPro"
)

# -----------------------------------------------------------------------------
# Supported file extensions
# -----------------------------------------------------------------------------

SUPPORTED_EXTENSIONS <- c(
  "txt",
  "tsv",
  "csv"
)

# -----------------------------------------------------------------------------
# Logging status
# -----------------------------------------------------------------------------

LOG_STATUS <- c(

  SUCCESS = "SUCCESS",

  INFO = "INFO",

  WARNING = "WARNING",

  ERROR = "ERROR"

)

# -----------------------------------------------------------------------------
# Default plot size
# -----------------------------------------------------------------------------

DEFAULT_FIGURE_WIDTH <- 8

DEFAULT_FIGURE_HEIGHT <- 6

DEFAULT_DPI <- 300

# -----------------------------------------------------------------------------
# Default export formats
# -----------------------------------------------------------------------------

SUPPORTED_PLOT_FORMATS <- c(

  "pdf",

  "png",

  "svg"

)
