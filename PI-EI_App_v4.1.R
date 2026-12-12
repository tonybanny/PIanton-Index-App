
#############################################################################
#  Plankton Index of Ecological Integrity (PI-EI) Platform  -  v4.0
#  A dynamic tool for marine ecological assessment
#
#  v4.0 restructures the v3 application. The scientific core of v3 (data
#  processing, reference envelope, PI calculation) is carried over unchanged;
#  everything around it has been rebuilt:
#    * navbar layout with dropdown menus and sub-tabs; slim accordion sidebar
#    * flexible reference period (slider / typed years / chosen years / dates)
#    * working optional Parameter 3 (pairwise envelopes + 3-D view)
#    * PI computed per point, so per-station, per-year, per-month and
#      per-season PI (with Wilson confidence intervals) are exact
#    * robust trend statistics (Mann-Kendall, Sen's slope, LOESS, Pettitt)
#    * envelope plot in data units with filled density contours, inside /
#      outside test points and contour-visibility controls
#    * Standard EQR or Bi-directional EQR - computed one at a time, on demand
#    * user-defined indicator ratios (A / B) for EQR
#    * bootstrap uncertainty, class-membership probabilities
#    * robust data summary, outlier detection and outlier treatment
#    * advanced analytics with written interpretations
#    * spatial module: labels on/off, points / bubbles / heatmap / IDW surface
#      / clusters, basemaps, palettes, animated space-time maps
#    * environmental module with ML driver analysis and policy guidance
#    * report generator (HTML / Word / PDF) and data exports
#
#  v4.1 (research & teaching edition):
#    * new import engine: format detected from file content; encodings
#      (UTF-8, Latin-1, UTF-16), delimiters, decimal commas, '<DL' values,
#      title rows, DMS coordinates, long format, zip / gz; Import & Mapping page
#    * demo data removed automatically when user data are imported
#    * autocorrelation-corrected Mann-Kendall, seasonal Kendall, BH adjustment
#    * seasonal-coverage check, season-adjusted PI, reference stability, power
#    * insight engine, parameter-pair advisor, Learning Lab simulators
#############################################################################

# ---------------------------------------------------------------- packages
.required_pkgs <- c("shiny", "bslib", "shinyjs", "DT", "plotly", "dplyr",
                    "tidyr", "ggplot2", "readr", "readxl", "leaflet", "magrittr")
.optional_pkgs <- c("randomForest", "mgcv", "rmarkdown", "knitr", "openxlsx",
                    "leaflet.extras", "MASS", "cluster")

.missing <- .required_pkgs[!vapply(.required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.missing)) {
  message("Installing missing required packages: ", paste(.missing, collapse = ", "))
  install.packages(.missing)
}

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(shinyjs)
  library(DT)
  library(plotly)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(readr)
  library(readxl)
  library(leaflet)
  library(magrittr)
})

if (utils::packageVersion("bslib") < "0.6.0" || utils::packageVersion("shiny") < "1.7.5") {
  stop("PI-EI v4 needs bslib >= 0.6.0 and shiny >= 1.7.5. Please run: install.packages(c('bslib', 'shiny'))")
}

has_pkg <- function(p) requireNamespace(p, quietly = TRUE)
.missing_opt <- .optional_pkgs[!vapply(.optional_pkgs, has_pkg, logical(1))]
if (length(.missing_opt)) {
  message("Optional packages not installed (related features degrade gracefully): ",
          paste(.missing_opt, collapse = ", "),
          "\n  install.packages(c(", paste0('"', .missing_opt, '"', collapse = ", "), "))")
}

options(shiny.maxRequestSize = 200 * 1024^2)

# Null-coalescing helper (defined locally so it does not depend on rlang)
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0) return(b)
  if (length(a) == 1 && !is.list(a) && is.na(a)) return(b)
  a
}

# ======================Define helper functions====================#
# v4: robust date parser used everywhere a character column is turned into a
# Date. It never throws (v3 could crash on text such as "Site A"), accepts the
# common ISO / European / US formats - choosing the one that parses most values -
# and Excel serial numbers.
safe_as_date <- function(v) {
  if (inherits(v, "Date")) return(v)
  if (inherits(v, "POSIXt")) return(as.Date(v))
  if (is.numeric(v)) {
    out <- rep(as.Date(NA), length(v)); ok <- is.finite(v) & v > 20000 & v < 80000
    out[ok] <- as.Date(v[ok], origin = "1899-12-30"); return(out)
  }
  x <- trimws(as.character(v)); best <- rep(as.Date(NA), length(x)); bestn <- 0
  for (f in c("%Y-%m-%d", "%d/%m/%Y", "%d.%m.%Y", "%m/%d/%Y", "%Y/%m/%d", "%d-%m-%Y", "%Y-%m-%d %H:%M:%S", "%d/%m/%Y %H:%M")) {
    d <- tryCatch(suppressWarnings(as.Date(x, format = f)), error = function(e) rep(as.Date(NA), length(x)))
    n <- sum(!is.na(d)); if (n > bestn) { best <- d; bestn <- n }
  }
  best
}
# FIX: single source of truth for deriving the temporal extent of a dataset.
# Handles a numeric Year column, Date/POSIXct columns and character dates, and
# returns NULL when no usable temporal information is present.
extract_year_range <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) return(NULL)

  years <- numeric(0)

  # 1. explicit year columns
  year_cols <- names(data)[grepl("^year$|_year$|^year_", names(data), ignore.case = TRUE)]
  for (cl in year_cols) {
    v <- suppressWarnings(as.numeric(data[[cl]]))
    v <- v[is.finite(v) & v > 1500 & v < 2200]
    if (length(v)) years <- c(years, v)
  }

  # 2. Date / POSIXct columns, and character columns that parse as dates
  if (!length(years)) {
    for (cl in names(data)) {
      v <- data[[cl]]
      if (inherits(v, "Date") || inherits(v, "POSIXt")) {
        y <- suppressWarnings(as.numeric(format(v, "%Y")))
        years <- c(years, y[is.finite(y)])
      } else if (is.character(v) && grepl("date|time", cl, ignore.case = TRUE)) {
        d <- safe_as_date(v)
        y <- suppressWarnings(as.numeric(format(d, "%Y")))
        years <- c(years, y[is.finite(y)])
      }
    }
  }

  years <- years[is.finite(years) & years > 1500 & years < 2200]
  if (!length(years)) return(NULL)
  c(floor(min(years)), ceiling(max(years)))
}


load_data_file <- function(datapath, filename) {
  ext <- tools::file_ext(filename)
  
  if (ext == "csv") {
    return(read_csv(datapath, show_col_types = FALSE))
  } else if (ext %in% c("xlsx", "xls")) {
    return(read_excel(datapath))
  } else {
    stop("Unsupported file format. Please use CSV or Excel files.")
  }
}


############################################
## Parameter Choice
############################################
# FIXED: Robust parameter choice updating with comprehensive validation
##1. Enhanced Parameter Validation

update_parameter_choices <- function(session, data, type) {
  tryCatch({
    if (is.null(data) || !is.data.frame(data) || ncol(data) == 0) {
      return()
    }
    
    # Enhanced numeric column detection
    numeric_cols <- names(data)[sapply(data, function(x) {
      if (!is.numeric(x)) return(FALSE)
      valid_vals <- x[!is.na(x) & is.finite(x)]
      if (length(valid_vals) < 3) return(FALSE)
      if (var(valid_vals, na.rm = TRUE) <= 1e-10) return(FALSE)
      return(TRUE)
    })]
    
    # Safe parameter updates with fallbacks
    tryCatch({
      updateSelectInput(session, "param1", 
                        choices = numeric_cols,
                        selected = if(length(numeric_cols) >= 1) numeric_cols[1] else NULL)
      updateSelectInput(session, "param2", 
                        choices = numeric_cols,
                        selected = if(length(numeric_cols) >= 2) numeric_cols[2] else numeric_cols[1])
      # FIX: Parameter 3 is optional and was never populated, so the control
      # rendered as an empty (apparently missing) dropdown. It now offers an
      # explicit "(none)" entry plus every candidate numeric column.
      updateSelectInput(session, "param3",
                        choices  = c("(none)" = "", numeric_cols),
                        selected = "")
    }, error = function(e) {
      cat("Parameter update error:", e$message, "\n")
    })
  }, error = function(e) {
    showNotification("Parameter selection updated with warnings", type = "message")
  })
}


##################################
# Process Data
##################################

# OPTIMIZED PI ENVELOPE ANALYSIS - ENHANCED TEST DATASET ACCESS
# This section fixes the data access and validation issues in the PI envelope analysis

# FIXED: Enhanced process_data function with proper list structure validation
process_data <- function(ref_data, test_data, ref_start, ref_stop, params, bg_conc) {
  tryCatch({
    # Input validation
    if (is.null(ref_data) || !is.data.frame(ref_data) || nrow(ref_data) == 0) {
      stop("Invalid or empty reference data")
    }
    
    # Enhanced test data validation
    if (is.null(test_data)) {
      warning("No test data provided - PI analysis will use reference envelope only")
      test_processed <- NULL
    } else if (!is.data.frame(test_data) || nrow(test_data) == 0) {
      warning("Invalid test data format - proceeding with reference analysis only")
      test_processed <- NULL
    } else {
      test_numeric_cols <- sapply(test_data, is.numeric)
      if (sum(test_numeric_cols) < 2) {
        warning("Test data needs at least 2 numeric columns - using reference only")
        test_processed <- NULL
      } else {
        test_processed <- test_data
      }
    }
    
    # Filter reference data
    if ("Year" %in% names(ref_data)) {
      ref_filtered <- ref_data[ref_data$Year >= ref_start & ref_data$Year <= ref_stop, ]
      if (nrow(ref_filtered) == 0) {
        stop("No reference data found in the specified year range")
      }
    } else {
      ref_filtered <- ref_data
      warning("No 'Year' column found - using all reference data")
    }
    
    # Parameter validation
    if (!params$param1 %in% names(ref_filtered)) {
      numeric_cols <- names(ref_filtered)[sapply(ref_filtered, is.numeric)]
      if (length(numeric_cols) >= 1) {
        params$param1 <- numeric_cols[1]
        warning(paste("Parameter 1 not found, using:", params$param1))
      } else {
        stop("No suitable numeric columns found for Parameter 1")
      }
    }
    
    if (!params$param2 %in% names(ref_filtered)) {
      numeric_cols <- names(ref_filtered)[sapply(ref_filtered, is.numeric)]
      if (length(numeric_cols) >= 2) {
        params$param2 <- numeric_cols[2]
        warning(paste("Parameter 2 not found, using:", params$param2))
      } else {
        stop("No suitable numeric columns found for Parameter 2")
      }
    }
    
    # Process reference data
    param1_vals <- ref_filtered[[params$param1]]
    param2_vals <- ref_filtered[[params$param2]]
    
    valid_indices <- is.finite(param1_vals) & is.finite(param2_vals) & 
      !is.na(param1_vals) & !is.na(param2_vals) &
      param1_vals > 0 & param2_vals > 0
    
    if (sum(valid_indices) < 3) {
      stop("Need at least 3 valid positive values for envelope analysis")
    }
    
    reference_data <- data.frame(
      y1 = log(param1_vals[valid_indices] + bg_conc),
      y2 = log(param2_vals[valid_indices] + bg_conc)
    )
    # FIX: carry station / date / coordinate context through the pipeline.
    reference_data <- attach_context(reference_data, ref_filtered, which(valid_indices))

    # Optional third parameter, when supplied, is carried alongside y1/y2 so
    # downstream diagnostics can use it. It never alters the 2-D envelope.
    if (!is.null(params$param3) && nzchar(params$param3) &&
        params$param3 %in% names(ref_filtered)) {
      p3 <- suppressWarnings(as.numeric(ref_filtered[[params$param3]][valid_indices]))
      reference_data$y3 <- log(pmax(p3, 0) + bg_conc)
      attr(reference_data, "param3_name") <- params$param3
    }
    
    
    
    ##Solution: Implement intelligent parameter matching with multiple strategies:
    
    # FIXED: Enhanced parameter matching in process_data function (replace lines ~185-240)
    # Safe test data processing with intelligent parameter matching
    test_data_processed <- NULL
    
    if (!is.null(test_processed)) {
      tryCatch({
        # FIXED: Multi-strategy parameter matching
        find_matching_param <- function(target_param, available_cols) {
          # Strategy 1: Exact match
          if (target_param %in% available_cols) {
            return(target_param)
          }
          
          # Strategy 2: Case-insensitive match
          lower_cols <- tolower(available_cols)
          lower_target <- tolower(target_param)
          exact_match_idx <- which(lower_cols == lower_target)
          if (length(exact_match_idx) > 0) {
            message(paste("✓ Case-insensitive match:", available_cols[exact_match_idx[1]], "for", target_param))
            return(available_cols[exact_match_idx[1]])
          }
          
          # Strategy 3: Partial matching (remove special characters)
          clean_target <- gsub("[^A-Za-z0-9]", "", target_param)
          clean_cols <- gsub("[^A-Za-z0-9]", "", available_cols)
          partial_matches <- grep(clean_target, clean_cols, ignore.case = TRUE)
          if (length(partial_matches) > 0) {
            message(paste("✓ Partial match:", available_cols[partial_matches[1]], "for", target_param))
            return(available_cols[partial_matches[1]])
          }
          
          # Strategy 4: Fuzzy matching (similar names)
          # Check for common abbreviations or variations
          target_variants <- c(
            target_param,
            gsub("_", "", target_param),
            gsub("\\.", "", target_param),
            paste0(substr(target_param, 1, 3), collapse = "")
          )
          
          for (variant in target_variants) {
            fuzzy_matches <- grep(variant, available_cols, ignore.case = TRUE)
            if (length(fuzzy_matches) > 0) {
              message(paste("✓ Fuzzy match:", available_cols[fuzzy_matches[1]], "for", target_param))
              return(available_cols[fuzzy_matches[1]])
            }
          }
          
          return(NULL)
        }
        
        # Get numeric columns from test data
        test_numeric_cols <- names(test_processed)[sapply(test_processed, is.numeric)]
        
        if (length(test_numeric_cols) < 2) {
          warning("Test data needs at least 2 numeric columns")
          test_data_processed <- NULL
        } else {
          # Match param1
          test_param1 <- find_matching_param(params$param1, test_numeric_cols)
          
          # Match param2
          test_param2 <- find_matching_param(params$param2, test_numeric_cols)
          
          # Ensure param2 is different from param1
          if (!is.null(test_param2) && identical(test_param1, test_param2)) {
            remaining_cols <- setdiff(test_numeric_cols, test_param1)
            if (length(remaining_cols) > 0) {
              test_param2 <- remaining_cols[1]
              message(paste("✓ Using different column for param2:", test_param2))
            } else {
              test_param2 <- NULL
            }
          }
          
          # FIXED: Process only if BOTH parameters matched
          if (!is.null(test_param1) && !is.null(test_param2)) {
            test_param1_vals <- test_processed[[test_param1]]
            test_param2_vals <- test_processed[[test_param2]]
            
            test_valid_indices <- is.finite(test_param1_vals) & is.finite(test_param2_vals) & 
              !is.na(test_param1_vals) & !is.na(test_param2_vals) &
              test_param1_vals > 0 & test_param2_vals > 0
            
            if (sum(test_valid_indices) >= 1) {
              # Create data frame FIRST
              test_data_processed <- data.frame(
                y1 = log(test_param1_vals[test_valid_indices] + bg_conc),
                y2 = log(test_param2_vals[test_valid_indices] + bg_conc)
              )
              # FIX: same context propagation for the test dataset, so every PI
              # point remains traceable to its station, date and position.
              test_data_processed <- attach_context(
                test_data_processed, test_processed, which(test_valid_indices))

              if (!is.null(params$param3) && nzchar(params$param3)) {
                p3_col <- find_matching_param(params$param3, test_numeric_cols)
                if (!is.null(p3_col)) {
                  p3v <- suppressWarnings(as.numeric(test_processed[[p3_col]][test_valid_indices]))
                  test_data_processed$y3 <- log(pmax(p3v, 0) + bg_conc)
                }
              }
              
              # THEN set attributes
              attr(test_data_processed, "param1_name") <- test_param1
              attr(test_data_processed, "param2_name") <- test_param2
              attr(test_data_processed, "original_rows") <- sum(test_valid_indices)
              attr(test_data_processed, "ref_param1") <- params$param1
              attr(test_data_processed, "ref_param2") <- params$param2
              attr(test_data_processed, "match_quality") <- list(
                param1_match = if(test_param1 == params$param1) "exact" else "fuzzy",
                param2_match = if(test_param2 == params$param2) "exact" else "fuzzy"
              )
              
              message(paste("✅ Test data processed successfully:", sum(test_valid_indices), "valid points"))
            } else {
              warning("No valid test data points after filtering")
              test_data_processed <- NULL
            }
          } else {
            # Better diagnostic message
            missing <- c()
            if (is.null(test_param1)) missing <- c(missing, params$param1)
            if (is.null(test_param2)) missing <- c(missing, params$param2)
            
            warning(paste("Could not match parameters:", paste(missing, collapse = ", "), 
                          "in test data - proceeding with reference analysis only"))
            message("📋 Available columns in test data:", paste(test_numeric_cols, collapse = ", "))
            message("🔍 Looking for:", params$param1, "and", params$param2)
            message("💡 Tip: Ensure parameter names match between reference and test datasets")
            
            test_data_processed <- NULL
          }
        }
      }, error = function(e) {
        warning(paste("Test data processing failed:", e$message))
        # FIX: assigning to a local inside the handler had no effect on the
        # enclosing frame, so a failed match could leave stale data in place.
        test_data_processed <<- NULL
      })
    }
    
    
    
    # FIXED: Ensure result is ALWAYS a proper list structure
    result <- list(
      reference = reference_data,
      test = test_data_processed,
      metadata = list(
        ref_param1 = params$param1,
        ref_param2 = params$param2,
        test_param1 = if (!is.null(test_data_processed)) {
          attr(test_data_processed, "param1_name")
        } else {
          NULL
        },
        test_param2 = if (!is.null(test_data_processed)) {
          attr(test_data_processed, "param2_name")
        } else {
          NULL
        },
        ref_valid_points = nrow(reference_data),
        test_valid_points = if (!is.null(test_data_processed)) {
          nrow(test_data_processed)
        } else {
          0
        },
        background_conc = bg_conc,
        reference_period = paste(ref_start, "-", ref_stop),
        processing_time = Sys.time(),
        parameter_matching = if (!is.null(test_data_processed)) {
          list(
            param1_matched = identical(params$param1, attr(test_data_processed, "param1_name")),
            param2_matched = identical(params$param2, attr(test_data_processed, "param2_name"))
          )
        } else {
          NULL
        }
      )
    )
    
    # FIXED: Critical - validate result is a list before returning
    if (!is.list(result)) {
      stop("Internal error: result is not a list structure")
    }
    
    # FIXED: Validate list components exist
    if (is.null(result$reference) || is.null(result$metadata)) {
      stop("Internal error: result missing required components")
    }
    
    return(result)
    
  }, error = function(e) {
    stop(paste("Data processing failed:", e$message))
  })
}


# FIXED: Safe helper function for accessing result components
# FIX: shared helper that carries station / temporal / spatial context through
# the analytical pipeline. Without this, PI results cannot be attributed to a
# station, a date, or a location.
CONTEXT_PATTERNS <- list(
  station   = "^station$|^station_id$|^stn$|^site$|^site_id$|^sample_station$",
  date      = "^date$|^sample_date$|^datetime$",
  year      = "^year$",
  month     = "^month$",
  latitude  = "^lat$|^latitude$",
  longitude = "^lon$|^lng$|^long$|^longitude$"
)

find_context_column <- function(data, role) {
  if (is.null(data) || !is.data.frame(data)) return(NULL)
  hit <- names(data)[grepl(CONTEXT_PATTERNS[[role]], names(data), ignore.case = TRUE)]
  if (length(hit)) hit[1] else NULL
}

# Attaches the context columns of `source_df` (subset by `idx`) onto `target_df`.
# Missing context is left as NA rather than fabricated.
attach_context <- function(target_df, source_df, idx) {
  if (is.null(target_df) || nrow(target_df) == 0) return(target_df)

  n <- nrow(target_df)
  get_ctx <- function(role, coerce) {
    cl <- find_context_column(source_df, role)
    if (is.null(cl)) return(rep(NA, n))
    v <- source_df[[cl]][idx]
    if (length(v) != n) return(rep(NA, n))
    coerce(v)
  }

  target_df$Station   <- as.character(get_ctx("station",   as.character))
  target_df$Year      <- suppressWarnings(as.numeric(get_ctx("year",  as.numeric)))
  target_df$Month     <- suppressWarnings(as.numeric(get_ctx("month", as.numeric)))
  target_df$latitude  <- suppressWarnings(as.numeric(get_ctx("latitude",  as.numeric)))
  target_df$longitude <- suppressWarnings(as.numeric(get_ctx("longitude", as.numeric)))

  date_col <- find_context_column(source_df, "date")
  if (!is.null(date_col)) {
    dv <- source_df[[date_col]][idx]
    target_df$Date <- if (inherits(dv, "Date")) dv
                      else if (inherits(dv, "POSIXt")) as.Date(dv)
                      else safe_as_date(dv)

    # FIX: derivation only ran one way (Year+Month -> Date). A dataset carrying a
    # Date column but no separate Year/Month columns left Year and Month as NA,
    # which silently disabled every month- or year-based analysis: the
    # decomposition, cyclical-pattern, monthly and annual envelope panels all
    # fell back to their "no temporal information" placeholders.
    if (all(is.na(target_df$Year)))
      target_df$Year <- suppressWarnings(as.numeric(format(target_df$Date, "%Y")))
    if (all(is.na(target_df$Month)))
      target_df$Month <- suppressWarnings(as.numeric(format(target_df$Date, "%m")))
  } else if (all(is.finite(target_df$Year)) && all(is.finite(target_df$Month))) {
    # derive a usable date from Year + Month when no date column exists
    target_df$Date <- suppressWarnings(
      as.Date(sprintf("%04d-%02d-15", target_df$Year, target_df$Month)))
  } else {
    target_df$Date <- as.Date(rep(NA_character_, n))
  }

  target_df
}


# FIX: `intersect(candidates, names(df))[1]` yields NA_character_ when nothing
# matches, and NA passes an `is.null()` guard. This returns NULL instead.
first_match <- function(candidates, nms) {
  hit <- intersect(candidates, nms)
  if (length(hit) == 0) NULL else hit[1]
}

# FIX: guarantees usable Year and Month columns. If the dataset only carries a
# date column (a very common case), Year and Month are derived from it rather
# than the temporal analyses silently reporting "no month information".
ensure_temporal_columns <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) return(data)

  has_year  <- !is.null(first_match(c("Year", "year", "YEAR"), names(data)))
  has_month <- !is.null(first_match(c("Month", "month", "MONTH"), names(data)))
  if (has_year && has_month) return(data)

  dv <- NULL
  date_col <- find_context_column(data, "date")
  if (!is.null(date_col)) {
    v <- data[[date_col]]
    dv <- if (inherits(v, "Date")) v
          else if (inherits(v, "POSIXt")) as.Date(v)
          else safe_as_date(v)
  } else {
    # last resort: any column that parses as a date for most rows
    for (cl in names(data)) {
      v <- data[[cl]]
      if (inherits(v, "Date") || inherits(v, "POSIXt")) { dv <- as.Date(v); break }
      if (is.character(v)) {
        p <- safe_as_date(v)
        if (sum(!is.na(p)) > 0.8 * length(p)) { dv <- p; break }
      }
    }
  }
  if (is.null(dv) || all(is.na(dv))) return(data)

  if (!has_year)  data$Year  <- suppressWarnings(as.numeric(format(dv, "%Y")))
  if (!has_month) data$Month <- suppressWarnings(as.numeric(format(dv, "%m")))
  data
}


safe_get_metadata <- function(result, field, default = NULL) {
  # FIXED: Comprehensive validation
  if (!is.list(result)) {
    warning("Result is not a list structure")
    return(default)
  }
  
  if (is.null(result$metadata)) {
    warning("Result has no metadata component")
    return(default)
  }
  
  if (!is.list(result$metadata)) {
    warning("Metadata is not a list structure")
    return(default)
  }
  
  # Safe field access with error handling
  value <- tryCatch({
    result$metadata[[field]]
  }, error = function(e) {
    warning(paste("Error accessing metadata field:", field))
    default
  })
  
  if (is.null(value)) {
    return(default)
  }
  
  return(value)
}


##########################################
## Reference Envelope Calculation Function
##########################################
# FIXED: Enhanced Envelope Calculation with robust validation
# ---------------------------------------------------------------------------
# NOTE (unresolved, needs a domain decision - flagged, not silently changed):
#
# `p` is used for TWO different things in this application:
#   1. here, as an envelope "percentile" that scales the reference hull by
#      sqrt(qchisq(p, df = 2)); and
#   2. in PIcalc(), as the EXPECTED PROPORTION of test points inside the
#      envelope, against which the binomial test is run.
#
# Those two uses are only mutually consistent if the envelope actually contains
# proportion `p` of the reference distribution. It does not: a convex hull
# contains 100% of the reference points by construction, and scaling it
# outwards can only keep that at 100%. Measured coverage is 1.000 for every
# value of p.
#
# The original code computed the expansion factor and then clipped the result
# back into the unit square, which cancelled most of the expansion. That is
# preserved as the DEFAULT ("clip") so results do not change without a decision.
#
#   expansion = "clip"  (default) - original behaviour, bit-for-bit
#   expansion = "chisq"           - apply the expansion as apparently intended
#                                   (note: coverage is still 1.000, so this does
#                                   NOT make p consistent with PIcalc)
#   expansion = "peel"            - convex-hull peeling: repeatedly remove hull
#                                   vertices until <= p of the reference points
#                                   remain inside. This is the only option that
#                                   makes `p` mean what PIcalc assumes it means.
#
# Recommendation: "peel" is the statistically coherent choice, but it changes
# every PI value the application produces, so it must be a deliberate decision.
# ---------------------------------------------------------------------------
findEvn <- function(x, y, p = 0.9, sc = TRUE, expansion = c("clip", "chisq", "peel")) {
  # Input validation
  if (is.null(x) || is.null(y)) {
    stop("Input vectors cannot be NULL")
  }
  
  if (length(x) != length(y)) {
    stop("Input vectors must have the same length")
  }
  
  # Clean data - remove non-finite values
  valid_indices <- is.finite(x) & is.finite(y) & !is.na(x) & !is.na(y)
  
  if (sum(valid_indices) < 3) {
    stop("Need at least 3 finite, non-NA points for envelope calculation")
  }
  
  x_clean <- x[valid_indices]
  y_clean <- y[valid_indices]
  
  # Verify equal lengths after cleaning
  if (length(x_clean) != length(y_clean)) {
    min_length <- min(length(x_clean), length(y_clean))
    x_clean <- x_clean[1:min_length]
    y_clean <- y_clean[1:min_length]
  }
  
  tryCatch({
    # Normalization if requested
    if (sc) {
      x_range <- range(x_clean, na.rm = TRUE, finite = TRUE)
      y_range <- range(y_clean, na.rm = TRUE, finite = TRUE)
      
      x_span <- max(x_range[2] - x_range[1], 1e-8)
      y_span <- max(y_range[2] - y_range[1], 1e-8)
      
      x_norm <- pmax(0, pmin(1, (x_clean - x_range[1]) / x_span))
      y_norm <- pmax(0, pmin(1, (y_clean - y_range[1]) / y_span))
      
      scale_params <- list(
        x_min = x_range[1], x_max = x_range[2], x_span = x_span,
        y_min = y_range[1], y_max = y_range[2], y_span = y_span
      )
    } else {
      x_norm <- x_clean
      y_norm <- y_clean
      scale_params <- NULL
    }
    
    # Create points matrix
    points_matrix <- cbind(x_norm, y_norm)
    
    # Validate matrix dimensions
    if (ncol(points_matrix) != 2 || nrow(points_matrix) < 3) {
      stop("Invalid points matrix dimensions")
    }
    
    # Calculate convex hull
    hull_indices <- chull(points_matrix)
    
    if (length(hull_indices) < 3) {
      stop("Insufficient hull points generated")
    }
    
    hull_points <- points_matrix[hull_indices, , drop = FALSE]
    
    # Ensure hull is closed
    if (!identical(hull_points[1,], hull_points[nrow(hull_points),])) {
      hull_points <- rbind(hull_points, hull_points[1,])
    }
    
    expansion <- match.arg(expansion)

    # "peel": trim the hull until it contains at most proportion p of the
    # reference points, so that p is the actual coverage PIcalc assumes.
    if (identical(expansion, "peel")) {
      keep <- rep(TRUE, nrow(points_matrix))
      repeat {
        idx <- which(keep)
        if (length(idx) < 4) break
        h <- grDevices::chull(points_matrix[idx, 1], points_matrix[idx, 2])
        inner <- idx[-h]
        if (length(inner) < 3) break
        if (length(inner) / nrow(points_matrix) < p) break
        keep[idx[h]] <- FALSE
      }
      idx <- which(keep)
      if (length(idx) >= 3) {
        h <- grDevices::chull(points_matrix[idx, 1], points_matrix[idx, 2])
        hull_points <- points_matrix[idx[h], , drop = FALSE]
        if (!identical(hull_points[1, ], hull_points[nrow(hull_points), ])) {
          hull_points <- rbind(hull_points, hull_points[1, ])
        }
      }
    }

    # Statistical expansion
    expansion_factor <- if (identical(expansion, "peel")) 1 else sqrt(qchisq(p, df = 2))
    hull_centroid <- colMeans(hull_points[-nrow(hull_points), , drop = FALSE])
    
    if (any(!is.finite(hull_centroid))) {
      hull_centroid <- c(mean(x_clean, na.rm = TRUE), mean(y_clean, na.rm = TRUE))
    }
    
    # Expand hull
    expanded_hull <- t(apply(hull_points, 1, function(point) {
      direction <- point - hull_centroid
      direction_length <- sqrt(sum(direction^2))
      
      if (direction_length < 1e-10) {
        return(point)
      }
      
      expanded_point <- hull_centroid + direction * expansion_factor

      # ------------------------------------------------------------------
      # UNRESOLVED METHODOLOGICAL ISSUE - see the note above findEvn().
      # Default ("clip") reproduces the behaviour of the original code
      # exactly: the expansion above is computed and then clipped back into
      # the unit square, which cancels most of it. This is preserved as the
      # default so that results do not change silently.
      # ------------------------------------------------------------------
      if (identical(expansion, "clip")) {
        expanded_point <- pmax(0, pmin(1, expanded_point))
      }
      return(expanded_point)
    }))
    
    # Transform back to original scale if normalized
    if (!is.null(scale_params)) {
      expanded_hull[, 1] <- expanded_hull[, 1] * scale_params$x_span + scale_params$x_min
      expanded_hull[, 2] <- expanded_hull[, 2] * scale_params$y_span + scale_params$y_min
      
      hull_centroid_orig <- c(
        hull_centroid[1] * scale_params$x_span + scale_params$x_min,
        hull_centroid[2] * scale_params$y_span + scale_params$y_min
      )
    } else {
      hull_centroid_orig <- hull_centroid
    }
    
    # Calculate hull area
    hull_area <- tryCatch({
      n <- nrow(expanded_hull) - 1
      if (n >= 3) {
        0.5 * abs(sum(expanded_hull[1:n, 1] * expanded_hull[c(2:n, 1), 2] - 
                        expanded_hull[c(2:n, 1), 1] * expanded_hull[1:n, 2]))
      } else {
        0
      }
    }, error = function(e) 0)
    
    return(list(
      hull = expanded_hull,
      center = hull_centroid_orig,
      p = p,
      expansion_factor = expansion_factor,
      scale_params = scale_params,
      original_points = cbind(x_clean, y_clean),
      hull_area = hull_area,
      method = "convex_hull",
      n_hull_points = nrow(hull_points) - 1,
      n_valid_points = length(x_clean)
    ))
    
  }, error = function(e) {
    # Fallback to elliptical envelope
    tryCatch({
      data_center <- c(mean(x_norm, na.rm = TRUE), mean(y_norm, na.rm = TRUE))
      
      if (any(!is.finite(data_center))) {
        data_center <- c(0.5, 0.5)
      }
      
      sd_x <- sd(x_norm, na.rm = TRUE)
      sd_y <- sd(y_norm, na.rm = TRUE)
      
      if (!is.finite(sd_x) || sd_x < 1e-10) sd_x <- 0.1
      if (!is.finite(sd_y) || sd_y < 1e-10) sd_y <- 0.1
      
      angles <- seq(0, 2*pi, length.out = 50)
      radius_factor <- sqrt(qchisq(p, df = 2))
      
      ellipse_x <- data_center[1] + radius_factor * sd_x * cos(angles)
      ellipse_y <- data_center[2] + radius_factor * sd_y * sin(angles)
      
      ellipse_x <- pmax(0, pmin(1, ellipse_x))
      ellipse_y <- pmax(0, pmin(1, ellipse_y))
      
      ellipse_hull <- cbind(ellipse_x, ellipse_y)
      ellipse_hull <- rbind(ellipse_hull, ellipse_hull[1,])
      
      # Transform back to original scale
      if (!is.null(scale_params)) {
        ellipse_hull[, 1] <- ellipse_hull[, 1] * scale_params$x_span + scale_params$x_min
        ellipse_hull[, 2] <- ellipse_hull[, 2] * scale_params$y_span + scale_params$y_min
      } else {
        # No scaling was applied
        ellipse_hull_orig <- ellipse_hull
      }
      
      # Calculate ellipse area
      ellipse_area <- tryCatch({
        pi * radius_factor^2 * sd_x * sd_y
      }, error = function(e) 1.0)
      
      # Apply scale factor to area if data was scaled
      if (!is.null(scale_params)) {
        ellipse_area <- ellipse_area * scale_params$x_span * scale_params$y_span
        ellipse_hull_final <- ellipse_hull
      } else {
        ellipse_hull_final <- ellipse_hull
        ellipse_area <- ellipse_area
      }
      
      return(list(
        hull = ellipse_hull_final,
        center = if (!is.null(scale_params)) {
          c(data_center[1] * scale_params$x_span + scale_params$x_min,
            data_center[2] * scale_params$y_span + scale_params$y_min)
        } else {
          data_center
        },
        p = p,
        expansion_factor = radius_factor,
        scale_params = scale_params,
        original_points = cbind(x_clean, y_clean),
        hull_area = ellipse_area,
        method = "elliptical_fallback",
        fallback_reason = paste("Convex hull failed:", e$message),
        n_valid_points = length(x_clean)
      ))
      
    }, error = function(e2) {
      # Ultimate rectangular fallback with proper dimensions
      x_center <- mean(x_norm, na.rm = TRUE)
      y_center <- mean(y_norm, na.rm = TRUE)
      
      if (!is.finite(x_center)) x_center <- 0.5
      if (!is.finite(y_center)) y_center <- 0.5
      
      expansion_factor <- sqrt(qchisq(p, df = 2))
      x_range <- sd(x_norm, na.rm = TRUE) * expansion_factor
      y_range <- sd(y_norm, na.rm = TRUE) * expansion_factor
      
      if (!is.finite(x_range) || x_range < 1e-10) x_range <- 0.1
      if (!is.finite(y_range) || y_range < 1e-10) y_range <- 0.1
      
      # Create rectangular envelope
      rect_x <- c(x_center - x_range, x_center + x_range, 
                  x_center + x_range, x_center - x_range, x_center - x_range)
      rect_y <- c(y_center - y_range, y_center - y_range, 
                  y_center + y_range, y_center + y_range, y_center - y_range)
      
      rect_x <- pmax(0, pmin(1, rect_x))
      rect_y <- pmax(0, pmin(1, rect_y))
      
      # Ensure proper matrix construction
      rect_hull <- cbind(rect_x, rect_y)
      
      # Validate rectangular hull dimensions
      if (ncol(rect_hull) != 2) {
        rect_hull <- matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE)
      }
      
      # Transform back to original scale
      if (!is.null(scale_params)) {
        rect_hull[, 1] <- rect_hull[, 1] * scale_params$x_span + scale_params$x_min
        rect_hull[, 2] <- rect_hull[, 2] * scale_params$y_span + scale_params$y_min
        
        center_orig <- c(
          x_center * scale_params$x_span + scale_params$x_min,
          y_center * scale_params$y_span + scale_params$y_min
        )
      } else {
        center_orig <- c(x_center, y_center)
      }
      
      rect_area <- 4 * x_range * y_range
      if (!is.null(scale_params)) {
        rect_area <- rect_area * scale_params$x_span * scale_params$y_span
      }
      
      return(list(
        hull = rect_hull,
        center = center_orig,
        p = p,
        expansion_factor = expansion_factor,
        scale_params = scale_params,
        original_points = cbind(x_clean, y_clean),
        hull_area = rect_area,
        method = "rectangular_fallback",
        fallback_reason = paste("All methods failed. Errors:", e$message, "|", e2$message),
        n_valid_points = length(x_clean)
      ))
    })
  })
  
  # Fix 2: Point-in-polygon test with proper column handling
  is_inside_envelope <- function(x, y, envelope_result) {
    # FIXED: Enhanced input validation
    if (is.null(envelope_result) || is.null(envelope_result$hull)) {
      return(rep(FALSE, length(x)))
    }
    
    if (length(x) != length(y)) {
      min_len <- min(length(x), length(y))
      x <- x[1:min_len]
      y <- y[1:min_len]
    }
    
    hull <- envelope_result$hull
    
    # FIXED: Validate hull dimensions
    if (ncol(hull) != 2) {
      warning("Hull does not have proper dimensions")
      return(rep(FALSE, length(x)))
    }
    
    tryCatch({
      # FIXED: Enhanced point-in-polygon algorithm with dimension checks
      sapply(seq_along(x), function(i) {
        if (!is.finite(x[i]) || !is.finite(y[i])) {
          return(FALSE)
        }
        
        point_x <- x[i]
        point_y <- y[i]
        
        # Ray casting algorithm
        inside <- FALSE
        n_vertices <- nrow(hull) - 1  # Exclude closing point
        
        for (j in seq_len(n_vertices)) {
          k <- if (j == n_vertices) 1 else j + 1
          
          vertex1_x <- hull[j, 1]
          vertex1_y <- hull[j, 2]
          vertex2_x <- hull[k, 1]
          vertex2_y <- hull[k, 2]
          
          if (!all(is.finite(c(vertex1_x, vertex1_y, vertex2_x, vertex2_y)))) {
            next
          }
          
          if (((vertex1_y > point_y) != (vertex2_y > point_y)) &&
              (point_x < (vertex2_x - vertex1_x) * (point_y - vertex1_y) / (vertex2_y - vertex1_y) + vertex1_x)) {
            inside <- !inside
          }
        }
        
        return(inside)
      })
    }, error = function(e) {
      warning(paste("Point-in-polygon test failed:", e$message))
      return(rep(FALSE, length(x)))
    })
  }
  
  # Fix 3: Enhanced data validation with column matching
  validate_envelope_data <- function(data, x_col, y_col) {
    # FIXED: Comprehensive data validation
    if (is.null(data) || nrow(data) == 0) {
      return(list(valid = FALSE, message = "No data provided"))
    }
    
    if (!x_col %in% names(data) || !y_col %in% names(data)) {
      return(list(valid = FALSE, message = "Specified columns not found in data"))
    }
    
    x_vals <- data[[x_col]]
    y_vals <- data[[y_col]]
    
    # FIXED: Ensure equal column lengths
    if (length(x_vals) != length(y_vals)) {
      return(list(valid = FALSE, message = "X and Y columns have different lengths"))
    }
    
    # Check for sufficient valid data points
    valid_points <- is.finite(x_vals) & is.finite(y_vals) & !is.na(x_vals) & !is.na(y_vals)
    n_valid <- sum(valid_points)
    
    if (n_valid < 3) {
      return(list(valid = FALSE, message = paste("Insufficient valid data points:", n_valid, "found, need at least 3")))
    }
    
    # FIXED: Additional column dimension checks
    if (any(lengths(list(x_vals, y_vals)) == 0)) {
      return(list(valid = FALSE, message = "Empty columns detected"))
    }
    
    return(list(
      valid = TRUE, 
      message = "Data validation passed",
      n_total = length(x_vals),
      n_valid = n_valid,
      x_range = range(x_vals[valid_points], na.rm = TRUE),
      y_range = range(y_vals[valid_points], na.rm = TRUE)
    ))
  }
  
  # Fix 4: Safe envelope plotting with dimension validation
  safe_envelope_plot <- function(data, x_col, y_col, envelope_result, alpha = 0.3, color = "blue") {
    tryCatch({
      # FIXED: Validate all inputs have proper dimensions
      if (is.null(data) || is.null(envelope_result) || is.null(envelope_result$hull)) {
        return(ggplot() + ggtitle("Error: Invalid data or envelope"))
      }
      
      hull <- envelope_result$hull
      
      # FIXED: Ensure hull has proper dimensions
      if (ncol(hull) != 2 || nrow(hull) < 3) {
        return(ggplot() + ggtitle("Error: Invalid hull dimensions"))
      }
      
      # FIXED: Validate data columns match expected dimensions
      if (!x_col %in% names(data) || !y_col %in% names(data)) {
        return(ggplot() + ggtitle("Error: Column names not found"))
      }
      
      x_vals <- data[[x_col]]
      y_vals <- data[[y_col]]
      
      if (length(x_vals) != length(y_vals)) {
        min_len <- min(length(x_vals), length(y_vals))
        x_vals <- x_vals[1:min_len]
        y_vals <- y_vals[1:min_len]
      }
      
      # Create hull data frame with proper column names
      hull_df <- data.frame(
        x = hull[, 1],
        y = hull[, 2]
      )
      
      # FIXED: Validate hull data frame dimensions
      if (nrow(hull_df) < 3 || ncol(hull_df) != 2) {
        return(ggplot() + ggtitle("Error: Invalid hull data frame"))
      }
      
      # Create the plot
      p <- ggplot() +
        geom_polygon(data = hull_df, aes(x = x, y = y), 
                     alpha = alpha, fill = color, color = color) +
        geom_point(data = data.frame(x = x_vals, y = y_vals), 
                   aes(x = x, y = y), alpha = 0.6) +
        labs(
          title = paste("Dynamic Envelope (", round(envelope_result$p * 100), "% confidence)", sep = ""),
          subtitle = paste("Method:", envelope_result$method, 
                           "| Points:", envelope_result$n_valid_points,
                           "| Area:", round(envelope_result$hull_area, 2)),
          x = x_col,
          y = y_col
        ) +
        theme_minimal() +
        coord_fixed()
      
      return(p)
      
    }, error = function(e) {
      return(ggplot() + 
               ggtitle(paste("Plotting Error:", e$message)) +
               theme_minimal())
    })
  }
}


################################
## PI calculation function
################################

# ENHANCED PI CALCULATION WITH ADVANCED GEOMETRIC ALGORITHMS
# FIXED: Enhanced PIcalc function with optimized test dataset handling
# FIX: compute_envelope() was called by the temporal dynamics analysis but was
# never defined anywhere in the application. It is implemented here as a thin,
# matrix-oriented wrapper around findEvn() so that the temporal sliding-window
# analysis uses exactly the same envelope methodology as the main analysis.
compute_envelope <- function(points_matrix, p = 0.9) {
  if (is.null(points_matrix) || !is.matrix(points_matrix) && !is.data.frame(points_matrix)) {
    stop("compute_envelope: points_matrix must be a matrix or data frame")
  }
  points_matrix <- as.matrix(points_matrix)
  if (ncol(points_matrix) < 2) stop("compute_envelope: need two columns")
  if (nrow(points_matrix) < 3) stop("compute_envelope: need at least 3 points")

  env <- findEvn(points_matrix[, 1], points_matrix[, 2], p = p, sc = TRUE)

  hull <- env$hull
  n <- nrow(hull) - 1
  perimeter <- if (n >= 2) {
    sum(sqrt(rowSums((hull[-1, , drop = FALSE] - hull[-nrow(hull), , drop = FALSE])^2)))
  } else 0

  x_rng <- diff(range(hull[, 1], na.rm = TRUE))
  y_rng <- diff(range(hull[, 2], na.rm = TRUE))

  list(
    hull = hull,
    area = env$hull_area,
    # "volume" is retained for backwards compatibility with the temporal module:
    # it is the area scaled by the number of contributing observations.
    volume = env$hull_area * max(1, nrow(points_matrix)),
    perimeter = perimeter,
    centroid = env$center,
    aspect_ratio = if (is.finite(y_rng) && y_rng > 1e-12) x_rng / y_rng else NA_real_,
    n_points = nrow(points_matrix),
    method = env$method,
    p = p
  )
}


PIcalc <- function(test_data, envelope, p) {
  # FIXED: Enhanced input validation
  if (is.null(test_data) || !is.data.frame(test_data) || nrow(test_data) == 0) {
    warning("No test data provided - returning reference-based PI estimate")
    return(list(
      PI = p, # Return expected proportion as PI estimate
      newPoints = 0,
      totalPoints = 0,
      invalidPoints = 0,
      pointsInside = 0,
      pointsOutside = 0,
      expectedInside = 0,
      expectedOutside = 0,
      binomial_probability = NA,
      chi_square = 0,
      chi_square_pvalue = 1,
      wilson_confidence_interval = c(p - 0.1, p + 0.1),
      bootstrap_confidence_interval = c(p - 0.1, p + 0.1),
      inside_flags = logical(0),
      valid_flags = logical(0),
      envelope_area = envelope$hull_area,
      envelope_method = envelope$method,
      ecological_status = "Reference-based",
      statistical_significance = FALSE,
      effect_size = 0,
      reference_percentile = p,
      warning_message = "No test data - using reference baseline"
    ))
  }
  
  # FIXED: Validate envelope structure
  if (is.null(envelope) || is.null(envelope$hull)) {
    stop("Invalid envelope structure provided")
  }
  
  hull <- envelope$hull
  
  # FIXED: Enhanced point-in-polygon algorithm with better error handling
  point_in_polygon_robust <- function(point, polygon) {
    tryCatch({
      x <- point[1]
      y <- point[2]
      
      # Input validation
      if (!is.finite(x) || !is.finite(y)) return(FALSE)
      if (nrow(polygon) < 3) return(FALSE)
      
      n <- nrow(polygon)
      inside <- FALSE
      
      # Ray casting algorithm with enhanced edge case handling
      j <- n
      for (i in 1:n) {
        xi <- polygon[i, 1]
        yi <- polygon[i, 2]
        xj <- polygon[j, 1]
        yj <- polygon[j, 2]
        
        # FIXED: Handle edge cases better
        if (!all(is.finite(c(xi, yi, xj, yj)))) {
          j <- i
          next
        }
        
        # Check if point is exactly on vertex
        if (abs(x - xi) < 1e-12 && abs(y - yi) < 1e-12) {
          return(TRUE)
        }
        
        # Enhanced ray casting test
        if (((yi > y) != (yj > y)) && 
            (x < (xj - xi) * (y - yi) / (yj - yi) + xi)) {
          inside <- !inside
        }
        j <- i
      }
      
      return(inside)
    }, error = function(e) {
      warning(paste("Point-in-polygon test failed:", e$message))
      return(FALSE)
    })
  }
  
  # FIXED: Ensure hull is properly formatted and closed
  if (nrow(hull) < 3) {
    stop("Envelope hull has insufficient points")
  }
  
  # Ensure hull is properly closed for polygon calculations
  if (!identical(hull[1,], hull[nrow(hull),])) {
    hull <- rbind(hull, hull[1,])
  }
  
  # FIXED: Enhanced point-in-polygon algorithm with test data optimization
  point_in_polygon_optimized <- function(point, polygon) {
    tryCatch({
      x <- point[1]
      y <- point[2]
      
      # Enhanced input validation
      if (!is.finite(x) || !is.finite(y)) return(FALSE)
      if (nrow(polygon) < 3) return(FALSE)
      
      n <- nrow(polygon) - 1  # Exclude closing duplicate point
      inside <- FALSE
      
      # Optimized ray casting algorithm
      for (i in 1:n) {
        j <- if (i == n) 1 else i + 1
        
        xi <- polygon[i, 1]
        yi <- polygon[i, 2] 
        xj <- polygon[j, 1]
        yj <- polygon[j, 2]
        
        # Skip invalid vertices
        if (!all(is.finite(c(xi, yi, xj, yj)))) next
        
        # Check if point lies exactly on vertex
        if (abs(x - xi) < 1e-12 && abs(y - yi) < 1e-12) {
          return(TRUE)
        }
        
        # Enhanced ray casting test with numerical stability
        if (((yi > y) != (yj > y)) && 
            (x < (xj - xi) * (y - yi) / (yj - yi) + xi)) {
          inside <- !inside
        }
      }
      
      return(inside)
    }, error = function(e) {
      warning(paste("Point-in-polygon calculation failed:", e$message))
      return(FALSE)
    })
  }
  
  # FIXED: Vectorized processing for enhanced performance
  total_points <- nrow(test_data)
  inside_flags <- logical(total_points)
  valid_flags <- logical(total_points)
  
  # Process all test data points with optimized validation
  for (i in 1:total_points) {
    # FIXED: Enhanced coordinate extraction with error handling
    point_coords <- tryCatch({
      c(test_data$y1[i], test_data$y2[i])
    }, error = function(e) {
      c(NA, NA)
    })
    
    # Validate point coordinates
    if (all(is.finite(point_coords)) && !any(is.na(point_coords))) {
      valid_flags[i] <- TRUE
      inside_flags[i] <- point_in_polygon_optimized(point_coords, hull)
    }
  }
  
  # FIXED: Enhanced statistics calculation with test data optimization
  valid_count <- sum(valid_flags)
  inside_count <- sum(inside_flags[valid_flags])
  
  if (valid_count == 0) {
    stop("No valid test points found after processing")
  }
  
  # Calculate PI index with enhanced precision
  pi_index <- inside_count / valid_count
  expected_inside <- valid_count * p
  
  # FIXED: Advanced statistical testing with test data considerations
  # 1. Exact binomial test with enhanced error handling
  binom_test_result <- tryCatch({
    if (valid_count > 0 && p > 0 && p < 1) {
      binom.test(inside_count, valid_count, p, alternative = "two.sided")
    } else {
      list(p.value = NA)
    }
  }, error = function(e) {
    list(p.value = NA)
  })
  
  binom_p_value <- binom_test_result$p.value
  
  # 2. Enhanced Wilson confidence interval
  wilson_ci_enhanced <- tryCatch({
    if (valid_count > 0) {
      z <- qnorm(0.975)  # 95% CI
      p_hat <- pi_index
      n <- valid_count
      
      # Enhanced Wilson score formula
      denominator <- 1 + (z^2 / n)
      center_point <- (p_hat + (z^2 / (2*n))) / denominator
      margin_error <- (z / denominator) * sqrt((p_hat * (1 - p_hat) / n) + (z^2 / (4*n^2)))
      
      c(max(0, center_point - margin_error), min(1, center_point + margin_error))
    } else {
      c(0, 1)
    }
  }, error = function(e) c(0, 1))
  
  # 3. Enhanced Chi-square test with Yates correction
  chi_square_enhanced <- tryCatch({
    observed_vals <- c(inside_count, valid_count - inside_count)
    expected_vals <- c(expected_inside, valid_count - expected_inside)
    
    # Apply Yates continuity correction for small expected frequencies
    if (any(expected_vals < 5)) {
      chi_stat <- sum((abs(observed_vals - expected_vals) - 0.5)^2 / expected_vals)
    } else {
      chi_stat <- sum((observed_vals - expected_vals)^2 / expected_vals)
    }
    
    chi_p_value <- pchisq(chi_stat, df = 1, lower.tail = FALSE)
    
    list(statistic = chi_stat, p_value = chi_p_value)
  }, error = function(e) list(statistic = 0, p_value = 1))
  
  # FIXED: Advanced bootstrap confidence intervals for test data
  bootstrap_ci_enhanced <- tryCatch({
    if (valid_count >= 20) {  # Minimum sample size for bootstrap
      n_bootstrap <- min(2000, max(1000, valid_count * 10))
      bootstrap_pis <- replicate(n_bootstrap, {
        # Stratified bootstrap sampling
        sample_indices <- sample(which(valid_flags), valid_count, replace = TRUE)
        bootstrap_inside <- sum(inside_flags[sample_indices])
        bootstrap_inside / valid_count
      })
      
      # Remove any invalid bootstrap samples
      bootstrap_pis <- bootstrap_pis[is.finite(bootstrap_pis)]
      
      if (length(bootstrap_pis) > 0) {
        quantile(bootstrap_pis, c(0.025, 0.975), na.rm = TRUE)
      } else {
        wilson_ci_enhanced
      }
    } else {
      wilson_ci_enhanced  # Fall back to Wilson CI for small samples
    }
  }, error = function(e) wilson_ci_enhanced)
  
  
  # FIXED: Enhanced envelope area calculation with geometric validation
  envelope_area_enhanced <- tryCatch({
    if (nrow(hull) >= 4) {  # At least 3 unique points plus closure
      n <- nrow(hull) - 1  # Exclude duplicate closing point
      
      # Shoelace formula with enhanced numerical stability
      area_sum <- 0
      for (i in 1:n) {
        j <- if (i == n) 1 else i + 1
        area_sum <- area_sum + (hull[i, 1] * hull[j, 2] - hull[j, 1] * hull[i, 2])
      }
      
      area <- 0.5 * abs(area_sum)
      
      # Validate calculated area
      if (is.finite(area) && area > 0) {
        area
      } else {
        # Fallback area estimation
        hull_range_x <- diff(range(hull[, 1], na.rm = TRUE))
        hull_range_y <- diff(range(hull[, 2], na.rm = TRUE))
        hull_range_x * hull_range_y * 0.7854  # Approximate elliptical area
      }
    } else {
      0
    }
  }, error = function(e) 0)
  
  # FIXED: Enhanced ecological status determination
  ecological_status_enhanced <- if (is.finite(pi_index)) {
    if (pi_index >= 0.95) {
      "Pristine"
    } else if (pi_index >= 0.85) {
      "Excellent"
    } else if (pi_index >= 0.70) {
      "Good"
    } else if (pi_index >= 0.50) {
      "Moderate"
    } else if (pi_index >= 0.30) {
      "Poor"
    } else {
      "Degraded"
    }
  } else {
    "Undetermined"
  }
  
  # FIXED: Return comprehensive results with enhanced test data insights
  return(list(
    # Core PI Results
    PI = pi_index,
    newPoints = valid_count,
    totalPoints = total_points,
    invalidPoints = total_points - valid_count,
    pointsInside = inside_count,
    pointsOutside = valid_count - inside_count,
    expectedInside = expected_inside,
    expectedOutside = valid_count - expected_inside,
    
    # Enhanced Statistical Validation
    binomial_probability = binom_p_value,
    chi_square = chi_square_enhanced$statistic,
    chi_square_pvalue = chi_square_enhanced$p_value,
    wilson_confidence_interval = wilson_ci_enhanced,
    bootstrap_confidence_interval = bootstrap_ci_enhanced,
    
    # Data Quality Indicators
    inside_flags = inside_flags,
    valid_flags = valid_flags,
    data_completeness = valid_count / total_points,

    # FIX: per-point results keyed by station/date. This is what makes
    # station-level and temporal PI analysis possible at all.
    point_results = local({
      pr <- data.frame(
        y1      = test_data$y1,
        y2      = test_data$y2,
        inside  = inside_flags,
        valid   = valid_flags,
        stringsAsFactors = FALSE
      )
      for (cl in c("Station", "Date", "Year", "Month", "latitude", "longitude")) {
        pr[[cl]] <- if (cl %in% names(test_data)) test_data[[cl]] else NA
      }
      pr
    }),
    
    # Enhanced Envelope Characteristics
    envelope_area = envelope_area_enhanced,
    envelope_method = envelope$method,
    envelope_efficiency = pi_index,
    
    # Enhanced Ecological Assessment
    ecological_status = ecological_status_enhanced,
    statistical_significance = if (!is.na(binom_p_value)) binom_p_value < 0.05 else FALSE,
    effect_size = abs(pi_index - p),
    reference_percentile = p,
    
    # Test Data Optimization Results
    test_data_quality = case_when(
      valid_count / total_points >= 0.95 ~ "Excellent",
      valid_count / total_points >= 0.85 ~ "Good", 
      valid_count / total_points >= 0.70 ~ "Adequate",
      TRUE ~ "Poor"
    ),
    
    processing_warnings = if (total_points - valid_count > 0) {
      paste(total_points - valid_count, "invalid points excluded from analysis")
    } else {
      "All test points processed successfully"
    },
    
    # Enhanced Metadata
    analysis_timestamp = Sys.time(),
    hull_validation = "Enhanced geometric validation applied",
    optimization_level = "Advanced test dataset optimization"
  ))
}

#############################################################################
#  v4.1 DATA IMPORT ENGINE
#  Files are identified by their CONTENT (magic bytes), never only by the
#  extension, so a mislabelled file (an Excel workbook saved as .csv, a UTF-16
#  text export, an upper-case .XLSX) is still read by the right reader and no
#  binary file is ever passed to a text parser. All reader warnings are captured
#  into an import report instead of being printed to the console.
#############################################################################

# Special characters are built from code points (no literal non-ASCII characters in
# regular expressions) so parsing also works in non-UTF-8 / "C" locales.
.BOM <- rawToChar(as.raw(c(0xef, 0xbb, 0xbf)))
.NBSP <- intToUtf8(160); .DEG <- intToUtf8(176); .MASC <- intToUtf8(186)
strip_bom <- function(x) { x <- as.character(x); sub(.BOM, "", x, fixed = TRUE, useBytes = TRUE) }

# accent folding that does not depend on the locale (e.g. accented letters -> plain ASCII)
.ACC_FROM <- intToUtf8(c(224:229, 231:239, 241:246, 248:253, 255, 192:197, 199:207, 209:214, 216:221))
.ACC_TO <- "aaaaaaceeeeiiiinoooooouuuuyyAAAAAACEEEEIIIINOOOOOOUUUUY"
fold_accents <- function(x) {
  # works on code points, so it is independent of the session locale / declared encoding
  from <- utf8ToInt(.ACC_FROM); to <- utf8ToInt(.ACC_TO)
  vapply(as.character(x), function(z) {
    if (is.na(z)) return(NA_character_)
    cp <- tryCatch(utf8ToInt(z), error = function(e) NA_integer_)
    if (length(cp) == 1 && is.na(cp)) return(z)
    i <- match(cp, from); cp[!is.na(i)] <- to[i[!is.na(i)]]
    if (any(cp == 223L)) cp <- unlist(lapply(cp, function(k) if (k == 223L) c(115L, 115L) else k))   # sharp s -> ss
    cp[cp == 181L] <- 117L                                     # micro -> u
    cp <- cp[cp < 128L]                                        # drop remaining non-ASCII (e.g. degree sign)
    intToUtf8(cp)
  }, character(1), USE.NAMES = FALSE)
}

IMPORT_NA <- c("", "NA", "N/A", "n/a", "na", "NaN", "nan", "-", "--", "---", ".", "null", "NULL",
               "#N/A", "#VALUE!", "#DIV/0!", "nd", "ND", "n.d.", "missing", "?")

sniff_format <- function(path, name = basename(path)) {
  hdr <- readBin(path, "raw", n = 8)
  ext <- tolower(tools::file_ext(name))
  if (length(hdr) >= 4 && identical(hdr[1:4], as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
    lst <- tryCatch(utils::unzip(path, list = TRUE)$Name, error = function(e) character(0))
    if (any(grepl("^xl/", lst))) return("xlsx")
    if ("mimetype" %in% lst || any(grepl("^content.xml$", lst))) return("ods")
    if (length(lst) == 1) return("zip_single")
    return("zip")
  }
  if (length(hdr) >= 8 && identical(hdr[1:8], as.raw(c(0xd0, 0xcf, 0x11, 0xe0, 0xa1, 0xb1, 0x1a, 0xe1)))) return("xls")
  if (length(hdr) >= 2 && identical(hdr[1:2], as.raw(c(0x1f, 0x8b)))) return(if (ext == "rds") "rds" else "gz")
  if (length(hdr) >= 4 && identical(hdr[1:4], charToRaw("PAR1"))) return("parquet")
  if (ext %in% c("rds")) return("rds")
  if (ext %in% c("rdata", "rda")) return("rdata")
  if (ext %in% c("json", "geojson")) return("json")
  "text"
}

# ---------------------------------------------------------------- text
detect_encoding <- function(bytes) {
  n <- length(bytes); if (!n) return("UTF-8")
  if (n >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) return("UTF-8-BOM")
  if (n >= 2 && identical(bytes[1:2], as.raw(c(0xff, 0xfe)))) return("UTF-16LE")
  if (n >= 2 && identical(bytes[1:2], as.raw(c(0xfe, 0xff)))) return("UTF-16BE")
  nul <- bytes == as.raw(0)
  if (mean(nul) > 0.2) {                       # UTF-16 without BOM
    ev <- nul[seq(2, n, 2)]; od <- nul[seq(1, n, 2)]
    return(if (mean(ev) > mean(od)) "UTF-16LE" else "UTF-16BE")
  }
  txt <- rawToChar(bytes[!nul])
  if (validUTF8(txt)) "UTF-8" else "latin1"
}

read_text_lines <- function(path, encoding = "auto", gz = FALSE) {
  con0 <- if (gz) gzfile(path, "rb") else file(path, "rb")
  bytes <- readBin(con0, "raw", n = 5e7); close(con0)
  enc <- if (encoding == "auto") detect_encoding(utils::head(bytes, 200000)) else encoding
  if (enc %in% c("UTF-16LE", "UTF-16BE")) {
    txt <- tryCatch(iconv(list(bytes), from = enc, to = "UTF-8"), error = function(e) NA_character_)
    if (is.na(txt)) { bytes <- bytes[bytes != as.raw(0)]; txt <- rawToChar(bytes) }
  } else {
    if (enc == "UTF-8-BOM") bytes <- bytes[-(1:3)]
    bytes <- bytes[bytes != as.raw(0)]          # embedded NULs never reach the parser
    ctrl <- bytes < as.raw(0x09) | (bytes > as.raw(0x0d) & bytes < as.raw(0x20))
    if (length(bytes) && mean(ctrl) > 0.03) stop("This file does not look like a data table (it contains binary content). Please upload a CSV, TXT/TSV or Excel file.")
    txt <- rawToChar(bytes)
    if (enc == "latin1" || (!validUTF8(txt))) { txt <- iconv(txt, from = "windows-1252", to = "UTF-8", sub = "?"); enc <- "windows-1252 / latin1" }
  }
  Encoding(txt) <- "UTF-8"; txt <- strip_bom(txt)
  lines <- strsplit(txt, "\r\n|\n|\r", perl = TRUE)[[1]]
  list(lines = lines, encoding = if (enc == "UTF-8-BOM") "UTF-8 (BOM)" else enc)
}

count_delim <- function(lines, d) {
  if (d == "whitespace") return(lengths(regmatches(trimws(lines), gregexpr("[ \t]+", trimws(lines)))))
  # ignore delimiters inside double quotes
  clean <- gsub('"[^"]*"', "", lines)
  lengths(regmatches(clean, gregexpr(d, clean, fixed = TRUE)))
}

sniff_delimiter <- function(lines) {
  smp <- utils::head(lines[nzchar(trimws(lines))], 60)
  cands <- c(",", ";", "\t", "|", "whitespace")
  score <- vapply(cands, function(d) {
    k <- count_delim(smp, d); if (!length(k) || max(k) == 0) return(0)
    mode <- as.numeric(names(which.max(table(k[k > 0]))))
    mean(k == mode) * log1p(mode) * (if (d == "whitespace") 0.6 else 1)
  }, numeric(1))
  if (max(score) <= 0) return(",")
  cands[which.max(score)]
}

# first line whose field count matches the modal field count of the body
detect_header_line <- function(lines, d) {
  idx <- which(nzchar(trimws(lines)) & !grepl("^\\s*#", lines))
  if (!length(idx)) return(1)
  k <- count_delim(lines[idx], d); body <- utils::tail(k, max(5, floor(length(k) * 0.6)))
  mode <- as.numeric(names(which.max(table(body))))
  idx[which(k == mode)[1]] %||% idx[1]
}

# ------------------------------------------------- smart type conversion
parse_number_vec <- function(x, decimal = "auto", dl = "half", hint = "") {
  x0 <- trimws(as.character(x)); x0[x0 %in% IMPORT_NA] <- NA
  flag_lt <- grepl("^<\\s*", x0); flag_gt <- grepl("^>\\s*", x0)
  s <- gsub("^[<>]=?\\s*", "", x0)
  s <- gsub(.NBSP, "", s, fixed = TRUE, useBytes = TRUE); s <- gsub("[ ']", "", s)              # spaces, nbsp, Swiss thousands apostrophe
  pct <- grepl("%$", s); s <- sub("%$", "", s)
  if (decimal == "auto") {
    cv <- s[!is.na(s) & grepl(",", s, fixed = TRUE)]
    thousands_only <- length(cv) > 0 && all(grepl("^-?[0-9]{1,3}(,[0-9]{3})+([.][0-9]+)?$", cv))
    comma_dec <- length(cv) > 0 && mean(grepl("^-?[0-9]*,[0-9]+([eE][-+]?[0-9]+)?$|^-?[0-9]{1,3}([.][0-9]{3})+,[0-9]+$", cv)) > 0.5
    decimal <- if (!length(cv)) "." else if (thousands_only && hint != ";") "." else if (comma_dec) "," else "."
  }
  if (decimal == ",") {
    # value by value: with a comma, points are thousands separators; without a comma,
    # a point is a thousands separator only in a strict 1.234.567 pattern
    hasc <- grepl(",", s, fixed = TRUE)
    th <- !hasc & grepl("^-?[0-9]{1,3}([.][0-9]{3})+$", s)
    s[hasc | th] <- gsub(".", "", s[hasc | th], fixed = TRUE)
    s <- sub(",", ".", s, fixed = TRUE)
  } else s <- gsub(",(?=[0-9]{3}(\\D|$))", "", s, perl = TRUE)
  v <- suppressWarnings(as.numeric(s))
  if (any(flag_lt & is.finite(v))) v[flag_lt] <- switch(dl, half = v[flag_lt] / 2, zero = 0, na = NA_real_, v[flag_lt])
  list(value = v, n_lt = sum(flag_lt & !is.na(x0)), n_gt = sum(flag_gt & !is.na(x0)), n_pct = sum(pct & !is.na(x0)), decimal = decimal)
}

parse_dms <- function(x) {
  s <- toupper(trimws(as.character(x)))
  vapply(s, function(z) {
    if (is.na(z) || !nzchar(z)) return(NA_real_)
    nums <- as.numeric(regmatches(z, gregexpr("[0-9]+([.][0-9]+)?", z, useBytes = TRUE))[[1]])
    if (!length(nums)) return(NA_real_)
    v <- nums[1] + (if (length(nums) > 1) nums[2] / 60 else 0) + (if (length(nums) > 2) nums[3] / 3600 else 0)
    if (startsWith(z, "-") || grepl("[SW] *$", z, useBytes = TRUE) || grepl("^[SW]", z, useBytes = TRUE)) v <- -v
    v
  }, numeric(1), USE.NAMES = FALSE)
}

clean_names_report <- function(nm) {
  orig <- nm
  nm <- trimws(gsub("[\r\n\t]+", " ", strip_bom(nm)))
  nm <- fold_accents(nm)
  nm[is.na(nm)] <- ""
  nm[is.na(nm) | !nzchar(nm)] <- paste0("V", which(is.na(nm) | !nzchar(nm)))
  nm <- gsub("[^A-Za-z0-9_.]+", "_", nm); nm <- gsub("_+", "_", nm); nm <- gsub("^_|_$", "", nm)
  nm[grepl("^[0-9]", nm)] <- paste0("X", nm[grepl("^[0-9]", nm)])
  nm[!nzchar(nm)] <- paste0("V", which(!nzchar(nm)))
  nm <- make.unique(nm, sep = "_")
  list(names = nm, renamed = data.frame(Original = orig, New = nm, stringsAsFactors = FALSE)[orig != nm, , drop = FALSE])
}

ID_LIKE <- paste0("^(station|site|stn|sample|sample_?id|id|code|name|taxon|taxa|species|group|cruise|region|area|zone|",
                  "type|class|flag|comments?|notes?|method|units?|ship|vessel|project)s?$|(_id|_code|_name)$")

clean_imported <- function(df, decimal = "auto", dl = "half", log = character(0), hint = "") {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  cn <- clean_names_report(names(df)); names(df) <- cn$names
  if (nrow(cn$renamed)) log <- c(log, sprintf("%d column name(s) cleaned (e.g. '%s' -> '%s')", nrow(cn$renamed), cn$renamed$Original[1], cn$renamed$New[1]))
  empty_col <- vapply(df, function(z) all(is.na(z) | trimws(as.character(z)) %in% IMPORT_NA), logical(1))
  if (any(empty_col)) { log <- c(log, sprintf("Removed %d empty column(s)", sum(empty_col))); df <- df[, !empty_col, drop = FALSE] }
  if (!ncol(df)) stop("The file contains no data columns.")
  empty_row <- apply(df, 1, function(r) all(is.na(r) | trimws(as.character(r)) %in% IMPORT_NA))
  if (any(empty_row)) { log <- c(log, sprintf("Removed %d empty row(s)", sum(empty_row))); df <- df[!empty_row, , drop = FALSE] }
  conv <- character(0); dl_total <- 0; dec_used <- character(0)
  for (v in names(df)) {
    z <- df[[v]]
    if (inherits(z, c("POSIXt", "Date")) || is.numeric(z) || is.logical(z)) next
    zc <- trimws(as.character(z)); zc[zc %in% IMPORT_NA] <- NA
    nn <- sum(!is.na(zc)); if (!nn) { df[[v]] <- NA_real_; next }
    is_coord <- grepl("^(lat|lon|long|latitude|longitude|x_coord|y_coord)$", v, ignore.case = TRUE)
    zz <- zc[!is.na(zc)]
    if (is_coord && mean(grepl(.DEG, zz, fixed = TRUE, useBytes = TRUE) | grepl(.MASC, zz, fixed = TRUE, useBytes = TRUE) | grepl("['\"NSEWnsew]", zz, useBytes = TRUE)) > 0.5) {
      df[[v]] <- parse_dms(zc); conv <- c(conv, paste0(v, " (degrees-minutes-seconds)")); next
    }
    if (grepl(ID_LIKE, v, ignore.case = TRUE) && !is_coord) { df[[v]] <- zc; next }
    # date / time-like text is never converted to a number (e.g. 23.01.1995, 1995-01-23, 12:30)
    if (grepl(ROLE_PATTERNS$Date, v, ignore.case = TRUE) ||
        mean(grepl("^[0-9]{1,4}[./-][0-9]{1,2}[./-][0-9]{1,4}( .*)?$|^[0-9]{1,2}:[0-9]{2}", zz)) > 0.5) { df[[v]] <- zc; next }
    pn <- parse_number_vec(zc, decimal, dl, hint)
    if (sum(!is.na(pn$value)) >= 0.9 * nn) {
      df[[v]] <- pn$value; dl_total <- dl_total + pn$n_lt; dec_used <- c(dec_used, pn$decimal)
      if (!is.numeric(z)) conv <- c(conv, v)
    } else df[[v]] <- zc
  }
  if (length(conv)) log <- c(log, sprintf("Converted text to numbers in %d column(s): %s", length(conv), paste(utils::head(conv, 8), collapse = ", ")))
  if (any(dec_used == ",")) log <- c(log, "Decimal commas detected and converted (e.g. 3,14 -> 3.14)")
  if (dl_total) log <- c(log, sprintf("%d '<detection limit' value(s) set to %s", dl_total, switch(dl, half = "half the limit", zero = "0", na = "NA", "the limit")))
  rownames(df) <- NULL
  list(data = df, log = log)
}

# ------------------------------------------------- column role detection
ROLE_PATTERNS <- list(
  Station   = "^(station|site|stn|station_?(id|name|code)|site_?(id|name|code)|location|loc|sample_?site|stationid)$",
  Date      = "^(date|sampling_?date|sample_?date|datetime|date_?time|time_?stamp|day|obs_?date|collection_?date)$",
  Year      = "^(year|yr|yyyy|sampling_?year|jahr|ano|annee)$",
  Month     = "^(month|mon|mm|sampling_?month|monat|mes|mois)$",
  latitude  = "^(lat|latitude|lat_?dd|lat_?dec|y|decimal_?latitude|lat_?n|breite)$",
  longitude = "^(lon|long|lng|longitude|lon_?dd|lon_?dec|x|decimal_?longitude|lon_?e|laenge)$")

detect_roles <- function(df) {
  nm <- names(df)
  stats::setNames(lapply(names(ROLE_PATTERNS), function(r) {
    hit <- nm[grepl(ROLE_PATTERNS[[r]], nm, ignore.case = TRUE)]
    if (!length(hit)) { cc <- tryCatch(find_context_column(df, tolower(r)), error = function(e) NULL); hit <- cc }
    if (length(hit)) hit[1] else ""
  }), names(ROLE_PATTERNS))
}

apply_roles <- function(df, roles, log = character(0)) {
  for (r in names(roles)) {
    src <- roles[[r]]; if (is.null(src) || !nzchar(src) || !src %in% names(df) || src == r) next
    if (r %in% names(df)) names(df)[names(df) == r] <- paste0(r, "_orig")
    names(df)[names(df) == src] <- r
    log <- c(log, sprintf("Column '%s' used as %s", src, r))
  }
  if ("Station" %in% names(df)) df$Station <- trimws(as.character(df$Station))
  for (r in c("latitude", "longitude")) if (r %in% names(df) && !is.numeric(df[[r]])) {
    v <- parse_number_vec(df[[r]])$value; if (mean(is.na(v)) > 0.5) v <- parse_dms(df[[r]]); df[[r]] <- v
  }
  if ("latitude" %in% names(df) && "longitude" %in% names(df)) {
    la <- df$latitude; lo <- df$longitude
    if (isTRUE(mean(abs(la) > 90, na.rm = TRUE) > 0.5) && isTRUE(mean(abs(lo) <= 90, na.rm = TRUE) > 0.5)) {
      df$latitude <- lo; df$longitude <- la; log <- c(log, "Latitude and longitude looked swapped and were exchanged")
    }
    bad <- sum(abs(df$latitude) > 90 | abs(df$longitude) > 180, na.rm = TRUE)
    if (bad) { df$latitude[abs(df$latitude) > 90] <- NA; df$longitude[abs(df$longitude) > 180] <- NA; log <- c(log, sprintf("%d impossible coordinate(s) set to NA", bad)) }
  }
  if ("Date" %in% names(df) && !inherits(df$Date, "Date")) {
    d <- safe_as_date(df$Date); ok <- mean(!is.na(d[!is.na(df$Date)]))
    if (ok > 0.5) { df$Date <- d; log <- c(log, sprintf("Dates parsed (%.0f%% of non-empty values)", 100 * ok)) }
  }
  for (r in c("Year", "Month")) if (r %in% names(df) && !is.numeric(df[[r]])) {
    v <- suppressWarnings(as.numeric(df[[r]]))
    if (r == "Month" && mean(is.na(v)) > 0.5) v <- match(tolower(substr(trimws(df[[r]]), 1, 3)), tolower(month.abb))
    df[[r]] <- v
  }
  list(data = df, log = log)
}

long_to_wide <- function(df, taxon_col, value_col, log = character(0)) {
  if (!taxon_col %in% names(df) || !value_col %in% names(df)) stop("Choose the taxon and value columns for long-format data.")
  vals <- suppressWarnings(as.numeric(df[[value_col]]))
  ids <- setdiff(names(df), c(taxon_col, value_col))
  ids <- ids[!vapply(df[ids], is.numeric, logical(1)) | ids %in% c("Year", "Month", "latitude", "longitude", "Depth", "depth")]
  key <- if (length(ids)) do.call(paste, c(lapply(df[ids], as.character), sep = "\r")) else rep("all", nrow(df))
  tx <- clean_names_report(unique(as.character(df[[taxon_col]])))
  taxa <- tx$names[match(as.character(df[[taxon_col]]), unique(as.character(df[[taxon_col]])))]
  agg <- stats::aggregate(vals, by = list(key = key, taxon = taxa), FUN = function(z) sum(z, na.rm = TRUE))
  wide <- stats::reshape(agg, idvar = "key", timevar = "taxon", direction = "wide")
  names(wide) <- sub("^x\\.", "", names(wide))
  first <- df[!duplicated(key), c(ids), drop = FALSE]; first$key <- key[!duplicated(key)]
  out <- merge(first, wide, by = "key", sort = FALSE); out$key <- NULL
  tcols <- setdiff(names(out), ids); out[tcols][is.na(out[tcols])] <- 0
  list(data = out, log = c(log, sprintf("Long format pivoted to wide: %d taxa x %d samples (absent taxa set to 0; duplicates summed)", length(tcols), nrow(out))))
}

# --------------------------------------------------------------- main reader
# opts: sheet, header_row (0 = auto), delimiter ("auto"/","/";"/"\t"/"|"/"whitespace"),
#       decimal ("auto"/"."/","), encoding ("auto"/...), dl ("half"/"limit"/"zero"/"na"),
#       layout ("wide"/"long"), taxon_col, value_col, roles (named list)
read_any <- function(path, name = basename(path), opts = list()) {
  o <- utils::modifyList(list(sheet = NULL, header_row = 0, delimiter = "auto", decimal = "auto", encoding = "auto",
                              dl = "half", layout = "wide", taxon_col = NULL, value_col = NULL, roles = NULL), opts)
  warns <- character(0); log <- character(0); info <- list(file = name)
  fmt <- sniff_format(path, name); info$format <- fmt
  ext <- tolower(tools::file_ext(name))
  if (fmt %in% c("xlsx", "xls") && !ext %in% c("xlsx", "xls", "xlsm")) log <- c(log, sprintf("File content is %s although the name ends in '.%s' - read as %s", toupper(fmt), ext, toupper(fmt)))
  if (fmt == "text" && ext %in% c("xlsx", "xls", "xlsm")) log <- c(log, sprintf("File is named .%s but contains plain text - read as delimited text", ext))
  raw <- withCallingHandlers(tryCatch({
    if (fmt %in% c("xlsx", "xls")) {
      sheets <- readxl::excel_sheets(path); info$sheets <- sheets
      sh <- o$sheet
      if (is.null(sh) || !nzchar(sh) || !sh %in% sheets) {
        sizes <- vapply(sheets, function(s) tryCatch(nrow(readxl::read_excel(path, sheet = s, col_names = FALSE, n_max = 2000, .name_repair = "minimal")) *
                                                       ncol(readxl::read_excel(path, sheet = s, col_names = FALSE, n_max = 5, .name_repair = "minimal")), error = function(e) 0), numeric(1))
        sh <- sheets[which.max(sizes)]
      }
      info$sheet <- sh
      hr <- o$header_row
      if (is.null(hr) || hr <= 0) {
        top <- readxl::read_excel(path, sheet = sh, col_names = FALSE, n_max = 30, col_types = "text", .name_repair = "minimal")
        filled <- rowSums(!is.na(top)); textish <- apply(top, 1, function(r) { r <- r[!is.na(r)]; length(r) > 0 && mean(is.na(suppressWarnings(as.numeric(r)))) > 0.5 })
        target <- max(filled)
        hr <- which(filled >= 0.6 * target & textish)[1]; if (is.na(hr)) hr <- 1
      }
      info$header_row <- hr
      if (hr > 1) log <- c(log, sprintf("Header found on row %d of sheet '%s' (rows above skipped)", hr, sh))
      readxl::read_excel(path, sheet = sh, skip = hr - 1, na = IMPORT_NA, guess_max = 5000, .name_repair = "minimal")
    } else if (fmt == "ods") {
      if (!has_pkg("readODS")) stop("This is an OpenDocument spreadsheet (.ods). Install the 'readODS' package or save the file as .xlsx / .csv.")
      readODS::read_ods(path, sheet = o$sheet %||% 1)
    } else if (fmt == "rds") { x <- readRDS(path); if (!is.data.frame(x)) stop("The .rds file does not contain a data frame."); x
    } else if (fmt == "rdata") { e <- new.env(); load(path, envir = e); dfs <- Filter(is.data.frame, mget(ls(e), envir = e)); if (!length(dfs)) stop("No data frame in the .RData file."); dfs[[1]]
    } else if (fmt == "json") { x <- jsonlite::fromJSON(path, flatten = TRUE); if (!is.data.frame(x)) x <- as.data.frame(x); x
    } else if (fmt == "parquet") { if (!has_pkg("arrow")) stop("Parquet files need the 'arrow' package."); as.data.frame(arrow::read_parquet(path))
    } else if (fmt %in% c("zip", "zip_single")) {
      lst <- utils::unzip(path, list = TRUE); cand <- lst$Name[grepl("\\.(csv|txt|tsv|xlsx|xls|dat)$", lst$Name, ignore.case = TRUE)]
      if (!length(cand)) stop("The .zip archive contains no CSV / Excel / text file.")
      td <- tempfile(); utils::unzip(path, files = cand[1], exdir = td)
      log <- c(log, sprintf("Read '%s' from the zip archive", cand[1]))
      inner <- read_any(file.path(td, cand[1]), cand[1], o); log <- c(log, inner$log); return(inner$data)
    } else {
      tl <- read_text_lines(path, o$encoding, gz = fmt == "gz"); lines <- tl$lines
      lines <- lines[!grepl("^\\s*$", lines)]
      if (!length(lines)) stop("The file is empty.")
      d <- if (o$delimiter == "auto") sniff_delimiter(lines) else o$delimiter
      hl <- if (!is.null(o$header_row) && o$header_row > 0) o$header_row else detect_header_line(lines, d)
      info$encoding <- tl$encoding; info$delimiter <- c(`,` = "comma", `;` = "semicolon", `\t` = "tab", `|` = "pipe", whitespace = "whitespace")[[d]]
      info$header_row <- hl
      if (hl > 1) log <- c(log, sprintf("Header found on line %d (%d preamble line(s) skipped)", hl, hl - 1))
      body <- lines[hl:length(lines)]; body <- body[!grepl("^\\s*#", body)]
      sep <- if (d == "whitespace") "" else d
      x <- utils::read.table(text = body, sep = sep, header = TRUE, quote = "\"", comment.char = "", fill = TRUE, check.names = FALSE,
                             colClasses = "character", na.strings = character(0), strip.white = TRUE, blank.lines.skip = TRUE,
                             encoding = "UTF-8", stringsAsFactors = FALSE)
      x
    }
  }, error = function(e) stop(conditionMessage(e), call. = FALSE)),
  warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") },
  message = function(m) invokeRestart("muffleMessage"))
  info$raw_rows <- nrow(raw); info$raw_cols <- ncol(raw)
  cl <- clean_imported(raw, o$decimal, o$dl, log, hint = if (identical(info$delimiter, "semicolon")) ";" else ""); df <- cl$data; log <- cl$log
  roles <- o$roles %||% detect_roles(df)
  ar <- apply_roles(df, roles, log); df <- ar$data; log <- ar$log
  if (identical(o$layout, "long") && length(o$taxon_col) && length(o$value_col)) {
    tc <- clean_names_report(o$taxon_col)$names; vc <- clean_names_report(o$value_col)$names
    lw <- long_to_wide(df, tc, vc, log); df <- lw$data; log <- lw$log
  }
  df <- ensure_temporal_columns(df)
  if (all(c("Year") %in% names(df))) {
    bad_y <- sum(df$Year < 1800 | df$Year > 2200, na.rm = TRUE)
    if (bad_y) { df$Year[df$Year < 1800 | df$Year > 2200] <- NA; log <- c(log, sprintf("%d implausible year value(s) set to NA", bad_y)) }
  }
  if ("Month" %in% names(df)) df$Month[!df$Month %in% 1:12] <- NA
  df$.row_id <- seq_len(nrow(df))
  info$rows <- nrow(df); info$cols <- ncol(df) - 1
  info$numeric <- length(numeric_vars(df)); info$roles <- detect_roles(df)
  if (length(warns)) log <- c(log, paste("Reader note:", unique(warns)))
  if (info$numeric < 1) log <- c(log, "WARNING: no numeric indicator columns were found - check the delimiter / decimal settings")
  list(data = df, log = log, info = info, warnings = unique(warns))
}

# Candidate taxon / value columns for long-format data
suggest_long_layout <- function(df) {
  chr <- names(df)[vapply(df, function(z) is.character(z) || is.factor(z), logical(1))]
  chr <- setdiff(chr, c("Station", "Date"))
  tax <- chr[vapply(chr, function(v) { u <- length(unique(df[[v]])); u >= 3 && u < nrow(df) / 2 }, logical(1))]
  num <- numeric_vars(df)
  list(likely_long = length(tax) >= 1 && length(num) <= 3 && nrow(df) > 20,
       taxon = tax[grepl("taxon|species|taxa|name|group|scientific", tax, ignore.case = TRUE)][1] %||% tax[1],
       value = num[grepl("abund|count|value|density|biomass|conc|n$", num, ignore.case = TRUE)][1] %||% num[1])
}

#############################################################################
#  v4 ANALYTICAL ENGINE
#  Everything below is new in v4 and is pure R (no Shiny), so each function
#  can be tested and reused outside the app.
#############################################################################

# ------------------------------------------------------------------ context
# attach_context() from v3 is extended so a hidden row id travels with every
# processed point. That id lets PI results be joined back to any other column
# of the test data (e.g. environmental variables) without guessing.
.attach_context_v3 <- attach_context
attach_context <- function(target_df, source_df, idx) {
  out <- .attach_context_v3(target_df, source_df, idx)
  if (!is.null(out) && nrow(out) > 0 && ".row_id" %in% names(source_df)) {
    out$.row_id <- source_df$.row_id[idx]
  }
  out
}

CONTEXT_ROLES <- c("station", "date", "year", "month", "latitude", "longitude")

context_columns <- function(df) {
  if (is.null(df)) return(character(0))
  hits <- unlist(lapply(CONTEXT_ROLES, function(r) find_context_column(df, r)))
  unique(c(hits, ".row_id", grep("^(day|doy|season|depth_layer)$", names(df),
                                  ignore.case = TRUE, value = TRUE)))
}

numeric_vars <- function(df, drop_context = TRUE) {
  if (is.null(df) || !is.data.frame(df)) return(character(0))
  nv <- names(df)[vapply(df, is.numeric, logical(1))]
  if (drop_context) nv <- setdiff(nv, context_columns(df))
  nv[vapply(nv, function(v) {
    x <- df[[v]]; x <- x[is.finite(x)]
    length(x) >= 3 && stats::var(x) > 1e-12
  }, logical(1))]
}

# Anchored so that taxon names are not mistaken for drivers (e.g. 'Dinoflagellates' is not DIN,
# 'Salpa' is not salinity, 'Chlorophyceae' is not chlorophyll)
ENV_PATTERN <- paste0("^(temp|sst|sbt)|temperature|salin|^sal($|[_ .])|^sss|chlorophyll|^chl($|[-_ .a])|",
                      "^din($|[_ .])|^dip($|[_ .])|^dsi($|[_ .])|nitrat|nitrit|^no[23x]($|[_ .])|^nh4|ammoni|phosphat|^po4|",
                      "silic|^si($|[_ .])|^sio[24]?|oxygen|^o2|^do($|[_ .])|secchi|turbid|^kd($|[_ .])|^ph($|[_ .])|pco2|alkalin|",
                      "^wind|^nao|light|^par($|[_ .])|^depth|^tn($|[_ .])|^tp($|[_ .])|total.?nitrogen|total.?phosph|discharge|^flow|",
                      "runoff|^mld|stratif|^spm|^tss|suspended")

guess_env_vars <- function(vars) vars[grepl(ENV_PATTERN, vars, ignore.case = TRUE)]
guess_taxa_vars <- function(vars) setdiff(vars, guess_env_vars(vars))

# Station identifier that always exists: the station column when present,
# otherwise a coordinate key, otherwise a single pseudo-station.
fill_station <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  if (!"Station" %in% names(df)) df$Station <- NA_character_
  miss <- is.na(df$Station) | df$Station == ""
  if (any(miss) && all(c("latitude", "longitude") %in% names(df))) {
    key <- ifelse(is.finite(df$latitude) & is.finite(df$longitude),
                  paste0(sprintf("%.3f", df$latitude), "N_", sprintf("%.3f", df$longitude), "E"),
                  NA_character_)
    df$Station[miss] <- key[miss]
  }
  df$Station[is.na(df$Station) | df$Station == ""] <- "All samples"
  df
}

season_of <- function(month, scheme = "met") {
  m <- suppressWarnings(as.integer(month))
  out <- rep(NA_character_, length(m))
  out[m %in% c(12, 1, 2)]  <- "Winter"
  out[m %in% c(3, 4, 5)]   <- "Spring"
  out[m %in% c(6, 7, 8)]   <- "Summer"
  out[m %in% c(9, 10, 11)] <- "Autumn"
  factor(out, levels = c("Winter", "Spring", "Summer", "Autumn"))
}

# ----------------------------------------------------------- reference period
# mode: "range" (from/to), "years" (any set of years), "dates" (date window)
filter_reference_period <- function(df, mode = "range", from = NULL, to = NULL,
                                    years = NULL, dates = NULL) {
  if (is.null(df) || nrow(df) == 0) return(df)
  df <- ensure_temporal_columns(df)
  ycol <- first_match(c("Year", "year", "YEAR"), names(df))
  if (mode == "dates" && length(dates) == 2 && all(!is.na(dates))) {
    dcol <- find_context_column(df, "date")
    if (!is.null(dcol)) {
      d <- safe_as_date(df[[dcol]])
      return(df[!is.na(d) & d >= as.Date(dates[1]) & d <= as.Date(dates[2]), , drop = FALSE])
    }
  }
  if (is.null(ycol)) return(df)
  y <- suppressWarnings(as.numeric(df[[ycol]]))
  if (mode == "years" && length(years)) {
    return(df[y %in% as.numeric(years), , drop = FALSE])
  }
  if (!is.null(from) && !is.null(to) && is.finite(from) && is.finite(to)) {
    lo <- min(from, to); hi <- max(from, to)
    return(df[is.finite(y) & y >= lo & y <= hi, , drop = FALSE])
  }
  df
}

describe_reference_period <- function(mode, from, to, years, dates) {
  switch(mode,
    range = paste0(from, "-", to),
    years = if (length(years)) paste0(length(years), " selected years (",
                                      paste(range(as.numeric(years)), collapse = "-"), ")") else "all years",
    dates = if (length(dates) == 2) paste(format(as.Date(dates)), collapse = " to ") else "all dates",
    "all data")
}

# ------------------------------------------------------------ robust summary
.skew <- function(x) { x <- x[is.finite(x)]; n <- length(x); if (n < 3) return(NA_real_)
  m <- mean(x); s <- stats::sd(x); if (s == 0) return(0); sum((x - m)^3) / n / s^3 }
.kurt <- function(x) { x <- x[is.finite(x)]; n <- length(x); if (n < 4) return(NA_real_)
  m <- mean(x); s <- stats::sd(x); if (s == 0) return(0); sum((x - m)^4) / n / s^4 - 3 }

# Outlier flags for one numeric vector. Returns a list with logical flags and
# the fences used, so treatment can winsorise to exactly those fences.
outlier_flags <- function(x, method = "iqr", k = NULL) {
  ok <- is.finite(x)
  flags <- rep(FALSE, length(x)); lower <- NA_real_; upper <- NA_real_; score <- rep(NA_real_, length(x))
  if (sum(ok) < 4) return(list(flags = flags, lower = lower, upper = upper, score = score))
  xv <- x[ok]
  if (method %in% c("iqr", "log_iqr")) {
    k <- k %||% 1.5
    tx <- if (method == "log_iqr") log10(pmax(xv, 0) + 1) else xv
    q <- stats::quantile(tx, c(0.25, 0.75), names = FALSE); iqr <- q[2] - q[1]
    lo <- q[1] - k * iqr; hi <- q[2] + k * iqr
    f <- tx < lo | tx > hi
    sc <- ifelse(tx < q[1], (q[1] - tx) / max(iqr, 1e-12), ifelse(tx > q[2], (tx - q[2]) / max(iqr, 1e-12), 0))
    if (method == "log_iqr") { lo <- 10^lo - 1; hi <- 10^hi - 1 }
  } else if (method == "hampel") {
    k <- k %||% 3.5
    med <- stats::median(xv); s <- stats::mad(xv)
    if (s < 1e-12) s <- stats::sd(xv) %||% 1
    sc <- abs(xv - med) / s; f <- sc > k; lo <- med - k * s; hi <- med + k * s
  } else { # z-score
    k <- k %||% 3
    m <- mean(xv); s <- stats::sd(xv); if (s < 1e-12) s <- 1
    sc <- abs(xv - m) / s; f <- sc > k; lo <- m - k * s; hi <- m + k * s
  }
  flags[ok] <- f; score[ok] <- sc
  list(flags = flags, lower = lo, upper = hi, score = score)
}

# Robust multivariate outliers (Mahalanobis distance on a robust covariance).
mv_outliers <- function(df, vars, alpha = 0.975, log_transform = TRUE) {
  X <- as.matrix(df[, vars, drop = FALSE])
  if (log_transform) X <- sign(X) * log10(abs(X) + 1)
  ok <- stats::complete.cases(X) & apply(X, 1, function(r) all(is.finite(r)))
  out <- rep(FALSE, nrow(X)); d2 <- rep(NA_real_, nrow(X))
  if (sum(ok) < length(vars) + 5) return(list(flags = out, d2 = d2, cutoff = NA_real_))
  Xs <- scale(X[ok, , drop = FALSE])
  keep <- apply(Xs, 2, function(c) all(is.finite(c)))
  Xs <- Xs[, keep, drop = FALSE]
  cv <- tryCatch({
    if (has_pkg("MASS")) { r <- MASS::cov.rob(Xs, method = "mcd"); list(center = r$center, cov = r$cov) }
    else list(center = colMeans(Xs), cov = stats::cov(Xs))
  }, error = function(e) list(center = colMeans(Xs), cov = stats::cov(Xs)))
  dd <- tryCatch(stats::mahalanobis(Xs, cv$center, cv$cov), error = function(e) rep(NA_real_, nrow(Xs)))
  cutoff <- stats::qchisq(alpha, df = ncol(Xs))
  d2[ok] <- dd; out[ok] <- is.finite(dd) & dd > cutoff
  list(flags = out, d2 = d2, cutoff = cutoff)
}

robust_summary <- function(df, vars, method = "iqr", k = NULL) {
  if (is.null(df) || !length(vars)) return(data.frame())
  rows <- lapply(vars, function(v) {
    x <- suppressWarnings(as.numeric(df[[v]])); xv <- x[is.finite(x)]
    of <- outlier_flags(x, method, k)
    if (!length(xv)) xv <- NA_real_
    data.frame(
      Variable = v, N = sum(is.finite(x)), Missing = sum(!is.finite(x)),
      `Missing %` = round(100 * mean(!is.finite(x)), 1),
      Mean = mean(xv, na.rm = TRUE), SD = stats::sd(xv, na.rm = TRUE),
      Median = stats::median(xv, na.rm = TRUE), MAD = stats::mad(xv, na.rm = TRUE),
      IQR = stats::IQR(xv, na.rm = TRUE), Min = suppressWarnings(min(xv, na.rm = TRUE)),
      P05 = stats::quantile(xv, 0.05, na.rm = TRUE, names = FALSE),
      P95 = stats::quantile(xv, 0.95, na.rm = TRUE, names = FALSE),
      Max = suppressWarnings(max(xv, na.rm = TRUE)),
      `CV %` = 100 * stats::sd(xv, na.rm = TRUE) / abs(mean(xv, na.rm = TRUE)),
      Skewness = .skew(xv), `Excess kurtosis` = .kurt(xv),
      Outliers = sum(of$flags), `Outliers %` = round(100 * mean(of$flags), 1),
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  num <- vapply(out, is.numeric, logical(1))
  out[num] <- lapply(out[num], function(z) signif(z, 4))
  out
}

outlier_table <- function(df, vars, method = "iqr", k = NULL, mv_alpha = 0.975) {
  if (method == "mahalanobis") {
    r <- mv_outliers(df, vars, alpha = mv_alpha)
    idx <- which(r$flags)
    if (!length(idx)) return(data.frame())
    return(data.frame(Row = idx, Variable = "(multivariate)", Value = NA_real_,
                      Score = round(r$d2[idx], 2), Lower = NA_real_, Upper = round(r$cutoff, 2)))
  }
  rows <- lapply(vars, function(v) {
    x <- suppressWarnings(as.numeric(df[[v]])); of <- outlier_flags(x, method, k)
    idx <- which(of$flags); if (!length(idx)) return(NULL)
    data.frame(Row = idx, Variable = v, Value = x[idx], Score = round(of$score[idx], 2),
               Lower = signif(of$lower, 4), Upper = signif(of$upper, 4))
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) data.frame() else out
}

# action: "remove", "winsorize", "median", "na"
treat_outliers <- function(df, vars, method = "iqr", k = NULL, action = "winsorize", mv_alpha = 0.975) {
  log <- character(0)
  if (method == "mahalanobis") {
    r <- mv_outliers(df, vars, alpha = mv_alpha)
    n <- sum(r$flags)
    if (n && action == "remove") df <- df[!r$flags, , drop = FALSE]
    else if (n) {
      for (v in vars) {
        x <- df[[v]]
        x[r$flags] <- if (action == "median") stats::median(x[!r$flags], na.rm = TRUE) else NA
        df[[v]] <- x
      }
    }
    log <- sprintf("Multivariate (robust Mahalanobis, alpha=%.3f): %d rows %s", mv_alpha, n,
                   switch(action, remove = "removed", median = "set to median", "set to NA (winsorising is not defined for multivariate flags)"))
    return(list(data = df, log = log))
  }
  drop_rows <- rep(FALSE, nrow(df))
  for (v in vars) {
    x <- suppressWarnings(as.numeric(df[[v]])); of <- outlier_flags(x, method, k)
    n <- sum(of$flags); if (!n) next
    if (action == "remove") drop_rows <- drop_rows | of$flags
    else if (action == "winsorize") {
      x[of$flags & x < of$lower] <- of$lower; x[of$flags & x > of$upper] <- of$upper; df[[v]] <- x
    } else if (action == "median") { x[of$flags] <- stats::median(x[!of$flags], na.rm = TRUE); df[[v]] <- x }
    else { x[of$flags] <- NA; df[[v]] <- x }
    log <- c(log, sprintf("%s: %d value(s) %s", v, n,
                          switch(action, remove = "flagged for row removal", winsorize = "winsorised to fences",
                                 median = "replaced by median", "set to NA")))
  }
  if (action == "remove" && any(drop_rows)) {
    log <- c(log, sprintf("Rows removed: %d", sum(drop_rows))); df <- df[!drop_rows, , drop = FALSE]
  }
  list(data = df, log = log)
}

# ------------------------------------------------------- proportions & trends
wilson_ci <- function(k, n, conf = 0.95) {
  z <- stats::qnorm(1 - (1 - conf) / 2)
  p <- ifelse(n > 0, k / n, NA_real_)
  den <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / den
  half <- (z / den) * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  data.frame(lower = pmax(0, ctr - half), upper = pmin(1, ctr + half))
}

# PI by any grouping of the per-point results (inside flags).
pi_by_group <- function(points, by) {
  if (is.null(points) || !nrow(points) || !all(by %in% names(points))) return(NULL)
  d <- points[points$valid %in% TRUE, , drop = FALSE]
  for (b in by) d <- d[!is.na(d[[b]]), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  out <- d %>% dplyr::group_by(dplyr::across(dplyr::all_of(by))) %>%
    dplyr::summarise(n = dplyr::n(), inside = sum(inside), PI = inside / n,
                     latitude = suppressWarnings(mean(latitude, na.rm = TRUE)),
                     longitude = suppressWarnings(mean(longitude, na.rm = TRUE)),
                     .groups = "drop") %>% as.data.frame()
  ci <- wilson_ci(out$inside, out$n); out$PI_lower <- ci$lower; out$PI_upper <- ci$upper
  out
}

pi_status <- function(pi) {
  as.character(cut(pi, c(-Inf, 0.30, 0.50, 0.70, 0.85, 0.95, Inf), right = FALSE,
                   labels = c("Degraded", "Poor", "Moderate", "Good", "Excellent", "Pristine")))
}

# Mann-Kendall trend test with tie correction + Sen's slope (95% CI)
mann_kendall <- function(x, t = seq_along(x)) {
  ok <- is.finite(x) & is.finite(t); x <- x[ok]; t <- t[ok]
  o <- order(t); x <- x[o]; t <- t[o]; n <- length(x)
  res <- list(n = n, S = NA_real_, Z = NA_real_, p = NA_real_, tau = NA_real_,
              sen = NA_real_, sen_lo = NA_real_, sen_hi = NA_real_, intercept = NA_real_,
              trend = "Insufficient data")
  if (n < 4) return(res)
  S <- 0
  for (i in 1:(n - 1)) S <- S + sum(sign(x[(i + 1):n] - x[i]))
  ties <- table(x); ties <- ties[ties > 1]
  varS <- (n * (n - 1) * (2 * n + 5) - sum(ties * (ties - 1) * (2 * ties + 5))) / 18
  Z <- if (S > 0) (S - 1) / sqrt(varS) else if (S < 0) (S + 1) / sqrt(varS) else 0
  p <- 2 * stats::pnorm(-abs(Z))
  ij <- utils::combn(n, 2)
  dt <- t[ij[2, ]] - t[ij[1, ]]; keep <- dt != 0
  slopes <- (x[ij[2, keep]] - x[ij[1, keep]]) / dt[keep]
  sen <- stats::median(slopes)
  N <- length(slopes); Ca <- stats::qnorm(0.975) * sqrt(varS)
  M1 <- floor((N - Ca) / 2); M2 <- ceiling((N + Ca) / 2 + 1)
  ss <- sort(slopes)
  res$S <- S; res$Z <- Z; res$p <- p; res$tau <- S / (0.5 * n * (n - 1))
  res$sen <- sen
  res$sen_lo <- if (M1 >= 1 && M1 <= N) ss[M1] else NA_real_
  res$sen_hi <- if (M2 >= 1 && M2 <= N) ss[M2] else NA_real_
  res$intercept <- stats::median(x - sen * t)
  res$trend <- if (p < 0.05) (if (S > 0) "Significant increase" else "Significant decrease")
               else if (p < 0.10) (if (S > 0) "Weak increase (p<0.10)" else "Weak decrease (p<0.10)")
               else "No significant trend"
  res
}

# Pettitt change-point test
pettitt_test <- function(x, t = seq_along(x)) {
  ok <- is.finite(x) & is.finite(t); x <- x[ok]; t <- t[ok]; o <- order(t); x <- x[o]; t <- t[o]
  n <- length(x); if (n < 6) return(list(k = NA, time = NA, p = NA, K = NA))
  r <- rank(x); U <- vapply(1:(n - 1), function(k) 2 * sum(r[1:k]) - k * (n + 1), numeric(1))
  K <- max(abs(U)); k <- which.max(abs(U))
  p <- min(1, 2 * exp((-6 * K^2) / (n^3 + n^2)))
  list(k = k, time = t[k], p = p, K = K, before = mean(x[1:k]), after = mean(x[(k + 1):n]))
}

trend_table <- function(df, value, time, group = NULL) {
  if (is.null(df) || !nrow(df)) return(data.frame())
  grp <- if (is.null(group)) list(all = df) else split(df, df[[group]])
  rows <- lapply(names(grp), function(g) {
    d <- grp[[g]]; mk <- mann_kendall(d[[value]], d[[time]])
    lmfit <- if (sum(is.finite(d[[value]])) >= 3) tryCatch(stats::lm(d[[value]] ~ d[[time]]), error = function(e) NULL) else NULL
    data.frame(Group = g, `N periods` = mk$n, `Mean` = mean(d[[value]], na.rm = TRUE),
               `Sen slope / yr` = mk$sen, `Sen 95% low` = mk$sen_lo, `Sen 95% high` = mk$sen_hi,
               `Kendall tau` = mk$tau, `MK p-value` = mk$p,
               `LM slope` = if (!is.null(lmfit)) unname(stats::coef(lmfit)[2]) else NA_real_,
               `LM R2` = if (!is.null(lmfit)) suppressWarnings(summary(lmfit)$r.squared) else NA_real_,
               Trend = mk$trend, check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  num <- vapply(out, is.numeric, logical(1)); out[num] <- lapply(out[num], function(z) signif(z, 4))
  out
}

# --------------------------------------------------------------- geometry
# Vectorised ray-casting point-in-polygon (polygon may be closed or open)
pip <- function(px, py, poly) {
  poly <- as.matrix(poly)
  if (nrow(poly) > 2 && isTRUE(all.equal(poly[1, ], poly[nrow(poly), ]))) poly <- poly[-nrow(poly), , drop = FALSE]
  n <- nrow(poly); inside <- rep(FALSE, length(px)); if (n < 3) return(inside)
  j <- n
  for (i in seq_len(n)) {
    xi <- poly[i, 1]; yi <- poly[i, 2]; xj <- poly[j, 1]; yj <- poly[j, 2]
    cond <- ((yi > py) != (yj > py)) & (px < (xj - xi) * (py - yi) / ((yj - yi) + 1e-300) + xi)
    cond[is.na(cond)] <- FALSE
    inside[cond] <- !inside[cond]; j <- i
  }
  inside & is.finite(px) & is.finite(py)
}

polygon_area <- function(poly) {
  poly <- as.matrix(poly); n <- nrow(poly); if (n < 3) return(0)
  x <- poly[, 1]; y <- poly[, 2]
  0.5 * abs(sum(x * c(y[-1], y[1]) - c(x[-1], x[1]) * y))
}

# Envelope + PI for an arbitrary pair of coordinates (used for Parameter 3,
# sensitivity analysis and per-year envelope dynamics)
envelope_pi <- function(ref_x, ref_y, test_x, test_y, p = 0.9, expansion = "clip") {
  env <- tryCatch(findEvn(ref_x, ref_y, p = p, expansion = expansion), error = function(e) NULL)
  if (is.null(env)) return(NULL)
  inside <- pip(test_x, test_y, env$hull)
  list(envelope = env, inside = inside, PI = mean(inside[is.finite(test_x) & is.finite(test_y)]))
}

# Gaussian KDE on a grid (MASS::kde2d when available, base fallback otherwise)
kde_grid <- function(x, y, n = 80, lims = NULL) {
  ok <- is.finite(x) & is.finite(y); x <- x[ok]; y <- y[ok]
  if (length(x) < 5) return(NULL)
  if (is.null(lims)) {
    rx <- range(x); ry <- range(y); px <- diff(rx) * 0.15; py <- diff(ry) * 0.15
    lims <- c(rx[1] - px, rx[2] + px, ry[1] - py, ry[2] + py)
  }
  bw <- function(v) { h <- 4 * 1.06 * min(stats::sd(v), stats::IQR(v) / 1.34) * length(v)^(-1/5); if (!is.finite(h) || h <= 0) stats::sd(v) + 1e-6 else h }
  if (has_pkg("MASS")) return(MASS::kde2d(x, y, n = n, lims = lims, h = c(bw(x), bw(y))))
  gx <- seq(lims[1], lims[2], length.out = n); gy <- seq(lims[3], lims[4], length.out = n)
  hx <- bw(x) / 4; hy <- bw(y) / 4
  ax <- outer(gx, x, "-") / hx; ay <- outer(gy, y, "-") / hy
  z <- tcrossprod(stats::dnorm(ax), stats::dnorm(ay)) / (length(x) * hx * hy)
  list(x = gx, y = gy, z = z)
}

# --------------------------------------------------------------- EQR engine
EQR_METRICS <- c(
  "Shannon diversity (H')"            = "shannon",
  "Simpson diversity (1-D)"           = "simpson",
  "Pielou evenness (J')"              = "evenness",
  "Taxon richness (S)"                = "richness",
  "Total abundance"                   = "total_abund",
  "Single indicator parameter"        = "single",
  "Custom ratio (A / B) - Ratio Builder" = "ratio",
  "Carnivore / Herbivore (legacy preset)" = "carn_herb"
)
HIGHER_IS_BETTER <- c("shannon", "simpson", "evenness", "richness")

eqr_recommendation <- function(metric) {
  if (metric %in% HIGHER_IS_BETTER) {
    list(mode = "standard",
         text = "Recommended: STANDARD EQR. Diversity, evenness and richness follow a 'more is better' logic, so the ratio Observed / Reference is ecologically meaningful.")
  } else {
    list(mode = "bidirectional",
         text = "Recommended: BI-DIRECTIONAL EQR. Abundances, ratios and single parameters have an optimum near the reference state - both increases (e.g. enrichment, blooms) and decreases (e.g. depletion) indicate departure from good status.")
  }
}

compute_metric <- function(df, spec) {
  if (is.null(df) || !nrow(df)) return(numeric(0))
  m <- spec$metric
  get_mat <- function(cols) {
    cols <- intersect(cols, names(df)); if (!length(cols)) return(NULL)
    M <- as.matrix(data.frame(lapply(df[, cols, drop = FALSE], function(z) suppressWarnings(as.numeric(z)))))
    M
  }
  if (m == "single") {
    v <- spec$single; if (is.null(v) || !v %in% names(df)) return(rep(NA_real_, nrow(df)))
    return(suppressWarnings(as.numeric(df[[v]])))
  }
  if (m %in% c("ratio", "carn_herb")) {
    num <- spec$num; den <- spec$den
    if (m == "carn_herb") {
      num <- grep("Calanus|Centropages|Temora|Acartia", names(df), ignore.case = TRUE, value = TRUE)
      den <- grep("Pseudocalanus|Oithona|Microsetella", names(df), ignore.case = TRUE, value = TRUE)
    }
    A <- get_mat(num); B <- get_mat(den)
    if (is.null(A) || is.null(B)) return(rep(NA_real_, nrow(df)))
    a <- rowSums(A, na.rm = TRUE); b <- rowSums(B, na.rm = TRUE)
    a[rowSums(is.finite(A)) == 0] <- NA; b[rowSums(is.finite(B)) == 0] <- NA
    eps <- spec$pseudo %||% 0
    r <- (a + eps) / (b + eps)
    r[!is.finite(r)] <- NA
    if (identical(spec$ratio_transform, "log10")) r <- log10(r)
    if (identical(spec$ratio_transform, "proportion")) r <- (a + eps) / (a + b + 2 * eps)
    return(r)
  }
  M <- get_mat(spec$taxa)
  if (is.null(M)) return(rep(NA_real_, nrow(df)))
  M[!is.finite(M) | M < 0] <- 0
  allzero <- rowSums(M) <= 0
  out <- switch(m,
    total_abund = rowSums(M),
    richness = rowSums(M > 0),
    shannon = apply(M, 1, function(x) { x <- x[x > 0]; if (!length(x)) return(NA_real_); p <- x / sum(x); -sum(p * log(p)) }),
    simpson = apply(M, 1, function(x) { x <- x[x > 0]; if (!length(x)) return(NA_real_); p <- x / sum(x); 1 - sum(p^2) }),
    evenness = apply(M, 1, function(x) { x <- x[x > 0]; if (length(x) <= 1) return(NA_real_); p <- x / sum(x); -sum(p * log(p)) / log(length(x)) }),
    rep(NA_real_, nrow(M)))
  out[allzero & m != "total_abund"] <- NA
  out
}

centre_stat <- function(x, stat = "median") {
  x <- x[is.finite(x)]; if (!length(x)) return(NA_real_)
  switch(stat,
    mean = mean(x),
    geomean = if (all(x > 0)) exp(mean(log(x))) else mean(x),
    p75 = stats::quantile(x, 0.75, names = FALSE),
    p90 = stats::quantile(x, 0.90, names = FALSE),
    stats::median(x))
}

# EQR for one or more test values against a reference distribution.
#   standard      : EQR = observed / reference           (more = better)
#   bidirectional : relative -> 1 - min(|obs-ref|/|ref| / max_dev, 1)
#                   percentile -> 1 - |2 F_ref(obs) - 1|  (F_ref = reference ECDF)
eqr_values <- function(obs, ref_vals, ref_centre, mode = "standard", opts = list()) {
  if (mode == "standard") {
    e <- obs / ref_centre
    if (isTRUE(opts$cap)) e <- pmin(e, 1)
    e[!is.finite(e)] <- NA
    return(pmax(e, 0))
  }
  method <- opts$bidir_method %||% "relative"
  if (method == "percentile") {
    rv <- sort(ref_vals[is.finite(ref_vals)]); n <- length(rv)
    q <- (vapply(obs, function(o) sum(rv < o) + 0.5 * sum(rv == o), numeric(1)) + 0.5) / (n + 1)
    e <- 1 - abs(2 * q - 1)
    e <- e / (1 - 1 / (n + 1))     # rescale so the reference median maps to 1
    return(pmin(pmax(e, 0), 1))
  }
  max_dev <- opts$max_dev %||% 1
  dev <- abs(obs - ref_centre) / max(abs(ref_centre), 1e-12)
  e <- 1 - pmin(dev / max_dev, 1)
  e[!is.finite(e)] <- NA
  e
}

eqr_class <- function(e, bounds = c(0.8, 0.6, 0.4, 0.2)) {
  b <- sort(bounds, decreasing = TRUE)
  out <- ifelse(e >= b[1], "High", ifelse(e >= b[2], "Good", ifelse(e >= b[3], "Moderate",
         ifelse(e >= b[4], "Poor", "Bad"))))
  out[!is.finite(e)] <- NA
  out
}
EQR_CLASS_COLOURS <- c(High = "#1f78ff", Good = "#2ecc71", Moderate = "#f1c40f", Poor = "#e67e22", Bad = "#e74c3c")
PI_STATUS_COLOURS <- c(Pristine = "#00b4d8", Excellent = "#1f78ff", Good = "#2ecc71",
                       Moderate = "#f1c40f", Poor = "#e67e22", Degraded = "#e74c3c")

# Full assessment with bootstrap uncertainty.
eqr_assess <- function(ref_vals, test_vals, mode = "standard", opts = list(), B = 1000,
                       bounds = c(0.8, 0.6, 0.4, 0.2), stat = "median", seed = 1) {
  ref_vals <- ref_vals[is.finite(ref_vals)]; test_vals <- test_vals[is.finite(test_vals)]
  if (length(ref_vals) < 3 || length(test_vals) < 1) return(NULL)
  rc <- centre_stat(ref_vals, stat); tc <- centre_stat(test_vals, stat)
  if (mode == "standard" && (!is.finite(rc) || rc <= 0)) {
    return(list(error = "Standard EQR needs a strictly positive reference value. Use the Bi-directional EQR, or a non-log ratio."))
  }
  e <- eqr_values(tc, ref_vals, rc, mode, opts)
  set.seed(seed)
  boot <- vapply(seq_len(B), function(i) {
    rv <- sample(ref_vals, replace = TRUE); tv <- sample(test_vals, replace = TRUE)
    rcb <- centre_stat(rv, stat); tcb <- centre_stat(tv, stat)
    eqr_values(tcb, rv, rcb, mode, opts)
  }, numeric(1))
  boot <- boot[is.finite(boot)]
  cls <- eqr_class(boot, bounds)
  probs <- vapply(names(EQR_CLASS_COLOURS), function(k) mean(cls == k), numeric(1))
  per_sample <- eqr_values(test_vals, ref_vals, rc, mode, opts)
  list(eqr = unname(e), class = eqr_class(e, bounds),
       ci = unname(stats::quantile(boot, c(0.025, 0.975), na.rm = TRUE)),
       ci80 = unname(stats::quantile(boot, c(0.10, 0.90), na.rm = TRUE)),
       boot = boot, class_probs = probs, confidence = unname(probs[eqr_class(e, bounds)]),
       ref_centre = rc, test_centre = tc,
       ref_ci = unname(stats::quantile(ref_vals, c(0.025, 0.975))),
       deviation_pct = 100 * (tc - rc) / abs(rc),
       direction = if (tc > rc) "Above reference" else if (tc < rc) "Below reference" else "At reference",
       n_ref = length(ref_vals), n_test = length(test_vals), mode = mode,
       per_sample = per_sample, ref_vals = ref_vals, test_vals = test_vals, bounds = bounds,
       stat = stat, opts = opts,
       mann_whitney_p = tryCatch(stats::wilcox.test(test_vals, ref_vals, exact = FALSE)$p.value, error = function(e) NA_real_))
}

# Grouped EQR (per station, per year, per station-year) with bootstrap CIs
eqr_grouped <- function(test_df, value_col, groups, ref_vals, mode, opts, bounds,
                        stat = "median", B = 200, min_n = 1) {
  if (is.null(test_df) || !nrow(test_df) || !all(groups %in% names(test_df))) return(NULL)
  d <- test_df[is.finite(test_df[[value_col]]), , drop = FALSE]
  for (g in groups) d <- d[!is.na(d[[g]]), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  keys <- interaction(d[groups], drop = TRUE, sep = " | ")
  parts <- split(seq_len(nrow(d)), keys)
  rows <- lapply(names(parts), function(k) {
    ix <- parts[[k]]; if (length(ix) < min_n) return(NULL)
    a <- eqr_assess(ref_vals, d[[value_col]][ix], mode, opts, B = B, bounds = bounds, stat = stat, seed = length(ix))
    if (is.null(a) || !is.null(a$error)) return(NULL)
    first <- d[ix[1], groups, drop = FALSE]
    cbind(first, data.frame(
      n = length(ix), value = a$test_centre, EQR = a$eqr, EQR_lower = a$ci[1], EQR_upper = a$ci[2],
      Class = a$class, Confidence = a$confidence, Deviation_pct = a$deviation_pct,
      latitude = if ("latitude" %in% names(d)) mean(d$latitude[ix], na.rm = TRUE) else NA_real_,
      longitude = if ("longitude" %in% names(d)) mean(d$longitude[ix], na.rm = TRUE) else NA_real_,
      stringsAsFactors = FALSE))
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) NULL else out
}

# ----------------------------------------------------- distribution compare
cliffs_delta <- function(x, y) {
  x <- x[is.finite(x)]; y <- y[is.finite(y)]
  if (!length(x) || !length(y)) return(NA_real_)
  if (length(x) * length(y) > 4e6) { x <- sample(x, 2000); y <- sample(y, 2000) }
  r <- rank(c(x, y)); nx <- length(x); ny <- length(y)
  U <- sum(r[seq_len(nx)]) - nx * (nx + 1) / 2
  2 * U / (nx * ny) - 1
}
effect_label <- function(d) {
  a <- abs(d)
  ifelse(!is.finite(a), "n/a", ifelse(a < 0.147, "Negligible", ifelse(a < 0.33, "Small", ifelse(a < 0.474, "Medium", "Large"))))
}

compare_groups <- function(a, b, vars, label_a = "Reference", label_b = "Test") {
  rows <- lapply(vars, function(v) {
    x <- suppressWarnings(as.numeric(a[[v]])); y <- suppressWarnings(as.numeric(b[[v]]))
    x <- x[is.finite(x)]; y <- y[is.finite(y)]
    if (length(x) < 3 || length(y) < 3) return(NULL)
    w <- tryCatch(stats::wilcox.test(y, x, exact = FALSE)$p.value, error = function(e) NA_real_)
    ks <- tryCatch(suppressWarnings(stats::ks.test(y, x)$p.value), error = function(e) NA_real_)
    cd <- cliffs_delta(y, x)
    data.frame(Variable = v, n_A = length(x), n_B = length(y),
               Median_A = stats::median(x), Median_B = stats::median(y),
               Change_pct = 100 * (stats::median(y) - stats::median(x)) / abs(stats::median(x)),
               Cliffs_delta = cd, Effect = effect_label(cd), Wilcoxon_p = w, KS_p = ks,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); if (is.null(out)) return(data.frame())
  out$Wilcoxon_p_adj <- stats::p.adjust(out$Wilcoxon_p, "BH")
  out$Direction <- ifelse(out$Wilcoxon_p_adj < 0.05, ifelse(out$Cliffs_delta > 0, "Higher in B", "Lower in B"), "No clear difference")
  names(out) <- sub("_A$", paste0(" (", label_a, ")"), sub("_B$", paste0(" (", label_b, ")"), names(out)))
  num <- vapply(out, is.numeric, logical(1)); out[num] <- lapply(out[num], function(z) signif(z, 4))
  out
}

# ------------------------------------------------------------- ordination
prep_matrix <- function(df, vars, transform = "log1p") {
  X <- as.matrix(data.frame(lapply(df[, vars, drop = FALSE], function(z) suppressWarnings(as.numeric(z)))))
  if (transform == "log1p") X <- sign(X) * log1p(abs(X))
  if (transform == "sqrt") X <- sign(X) * sqrt(abs(X))
  X
}

pca_ref_test <- function(ref, test, vars, transform = "log1p", nperm = 499) {
  vars <- intersect(vars, intersect(names(ref), names(test)))
  if (length(vars) < 2) return(NULL)
  Xr <- prep_matrix(ref, vars, transform); Xt <- prep_matrix(test, vars, transform)
  X <- rbind(Xr, Xt); grp <- c(rep("Reference", nrow(Xr)), rep("Test", nrow(Xt)))
  ok <- stats::complete.cases(X) & apply(X, 1, function(r) all(is.finite(r)))
  X <- X[ok, , drop = FALSE]; grp <- grp[ok]
  sds <- apply(X, 2, stats::sd); X <- X[, sds > 1e-12, drop = FALSE]
  if (ncol(X) < 2 || nrow(X) < 5) return(NULL)
  pc <- stats::prcomp(X, center = TRUE, scale. = TRUE)
  ve <- pc$sdev^2 / sum(pc$sdev^2)
  sc <- as.data.frame(pc$x[, 1:min(3, ncol(pc$x)), drop = FALSE]); sc$Group <- grp
  # permutation test on the distance between group centroids in full PC space
  cen_d <- function(g) sqrt(sum((colMeans(pc$x[g == "Reference", , drop = FALSE]) - colMeans(pc$x[g == "Test", , drop = FALSE]))^2))
  obs <- cen_d(grp); set.seed(11)
  perm <- vapply(seq_len(nperm), function(i) cen_d(sample(grp)), numeric(1))
  list(scores = sc, loadings = as.data.frame(pc$rotation[, 1:min(3, ncol(pc$rotation)), drop = FALSE]),
       var_exp = ve, centroid_dist = obs, perm_p = (sum(perm >= obs) + 1) / (nperm + 1), vars = colnames(X))
}

bray_curtis <- function(M) {
  M <- as.matrix(M); M[!is.finite(M) | M < 0] <- 0; n <- nrow(M)
  D <- matrix(0, n, n)
  for (i in seq_len(n - 1)) {
    a <- M[i, ]; rest <- M[(i + 1):n, , drop = FALSE]
    num <- rowSums(abs(sweep(rest, 2, a))); den <- rowSums(sweep(rest, 2, a, "+"))
    d <- ifelse(den > 0, num / den, 0); D[(i + 1):n, i] <- d; D[i, (i + 1):n] <- d
  }
  D
}

anosim_R <- function(D, grp, nperm = 299) {
  r <- rank(D[lower.tri(D)]); n <- nrow(D)
  idx <- which(lower.tri(D), arr.ind = TRUE)
  stat <- function(g) {
    within <- g[idx[, 1]] == g[idx[, 2]]
    (mean(r[!within]) - mean(r[within])) / (n * (n - 1) / 4)
  }
  obs <- stat(grp); set.seed(7)
  perm <- vapply(seq_len(nperm), function(i) stat(sample(grp)), numeric(1))
  list(R = obs, p = (sum(perm >= obs) + 1) / (nperm + 1))
}

pcoa_bray <- function(ref, test, vars, max_n = 400, transform = "sqrt") {
  vars <- intersect(vars, intersect(names(ref), names(test)))
  if (length(vars) < 2) return(NULL)
  set.seed(3)
  sr <- if (nrow(ref) > max_n / 2) ref[sample(nrow(ref), max_n / 2), ] else ref
  st <- if (nrow(test) > max_n / 2) test[sample(nrow(test), max_n / 2), ] else test
  M <- rbind(prep_matrix(sr, vars, transform), prep_matrix(st, vars, transform))
  grp <- c(rep("Reference", nrow(sr)), rep("Test", nrow(st)))
  ok <- rowSums(M, na.rm = TRUE) > 0; M <- M[ok, , drop = FALSE]; grp <- grp[ok]
  if (nrow(M) < 6) return(NULL)
  D <- bray_curtis(M)
  co <- stats::cmdscale(stats::as.dist(D), k = 2, eig = TRUE)
  pos <- co$eig[co$eig > 0]
  an <- anosim_R(D, grp)
  list(points = data.frame(Axis1 = co$points[, 1], Axis2 = co$points[, 2], Group = grp),
       var_exp = co$eig[1:2] / sum(pos), R = an$R, p = an$p, n = nrow(M))
}

cluster_analysis <- function(ref, test, vars, k = NULL, transform = "log1p", max_n = 800) {
  vars <- intersect(vars, intersect(names(ref), names(test)))
  if (length(vars) < 2) return(NULL)
  X <- rbind(prep_matrix(ref, vars, transform), prep_matrix(test, vars, transform))
  grp <- c(rep("Reference", nrow(ref)), rep("Test", nrow(test)))
  ok <- stats::complete.cases(X) & apply(X, 1, function(r) all(is.finite(r)))
  X <- X[ok, , drop = FALSE]; grp <- grp[ok]
  if (nrow(X) > max_n) { set.seed(5); s <- sample(nrow(X), max_n); X <- X[s, ]; grp <- grp[s] }
  X <- scale(X); X <- X[, apply(X, 2, function(c) all(is.finite(c))), drop = FALSE]
  if (nrow(X) < 10 || ncol(X) < 2) return(NULL)
  D <- stats::dist(X)
  sil_k <- 2:min(8, nrow(X) - 1)
  sil <- vapply(sil_k, function(kk) {
    set.seed(kk); km <- stats::kmeans(X, kk, nstart = 10)
    if (has_pkg("cluster")) mean(cluster::silhouette(km$cluster, D)[, 3]) else NA_real_
  }, numeric(1))
  best <- if (is.null(k) || k < 2) (if (all(is.na(sil))) 3 else sil_k[which.max(sil)]) else k
  set.seed(best); km <- stats::kmeans(X, best, nstart = 25)
  pc <- stats::prcomp(X)
  list(points = data.frame(PC1 = pc$x[, 1], PC2 = pc$x[, 2], Cluster = factor(km$cluster), Group = grp),
       k = best, silhouette = data.frame(k = sil_k, silhouette = sil),
       composition = as.data.frame.matrix(table(Cluster = km$cluster, Group = grp)),
       centers = km$centers, hc = stats::hclust(D, method = "ward.D2"), groups = grp)
}

cor_with_p <- function(df, vars, method = "pearson") {
  X <- as.matrix(data.frame(lapply(df[, vars, drop = FALSE], function(z) suppressWarnings(as.numeric(z)))))
  R <- suppressWarnings(stats::cor(X, use = "pairwise.complete.obs", method = method))
  n <- crossprod(!is.na(X))
  tt <- R * sqrt(pmax(n - 2, 1) / pmax(1 - R^2, 1e-12))
  P <- 2 * stats::pt(-abs(tt), df = pmax(n - 2, 1))
  diag(P) <- 0
  list(R = R, P = P, n = n)
}

# -------------------------------------------------------- spatial statistics
haversine_km <- function(lat1, lon1, lat2, lon2) {
  r <- base::pi / 180; dlat <- (lat2 - lat1) * r; dlon <- (lon2 - lon1) * r
  a <- sin(dlat / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin(dlon / 2)^2
  6371 * 2 * atan2(sqrt(a), sqrt(1 - a))
}
dist_matrix_km <- function(lat, lon) outer(seq_along(lat), seq_along(lat), function(i, j) haversine_km(lat[i], lon[i], lat[j], lon[j]))

morans_i <- function(x, lat, lon, nperm = 499) {
  ok <- is.finite(x) & is.finite(lat) & is.finite(lon); x <- x[ok]; lat <- lat[ok]; lon <- lon[ok]
  n <- length(x); if (n < 5 || stats::var(x) == 0) return(list(I = NA, p = NA, n = n, expected = NA))
  D <- dist_matrix_km(lat, lon); W <- ifelse(D > 0, 1 / D, 0); W <- W / rowSums(W)
  stat <- function(v) { z <- v - mean(v); (n / sum(W)) * sum(W * outer(z, z)) / sum(z^2) }
  obs <- stat(x); set.seed(9)
  perm <- vapply(seq_len(nperm), function(i) stat(sample(x)), numeric(1))
  list(I = obs, expected = -1 / (n - 1), p = (sum(abs(perm - mean(perm)) >= abs(obs - mean(perm))) + 1) / (nperm + 1), n = n)
}

getis_ord_gi <- function(x, lat, lon, d_km = NULL) {
  n <- length(x); if (n < 5) return(rep(NA_real_, n))
  D <- dist_matrix_km(lat, lon)
  if (is.null(d_km) || !is.finite(d_km)) d_km <- stats::median(D[D > 0])
  W <- (D <= d_km) * 1
  xb <- mean(x); s <- sqrt(mean(x^2) - xb^2); if (!is.finite(s) || s == 0) return(rep(0, n))
  wsum <- rowSums(W); num <- as.vector(W %*% x) - xb * wsum
  den <- s * sqrt((n * rowSums(W^2) - wsum^2) / (n - 1))
  num / den
}

idw_grid <- function(lat, lon, val, n = 70, power = 2, pad = 0.15) {
  ok <- is.finite(lat) & is.finite(lon) & is.finite(val); lat <- lat[ok]; lon <- lon[ok]; val <- val[ok]
  if (length(val) < 3) return(NULL)
  rl <- range(lat); ro <- range(lon); pl <- max(diff(rl) * pad, 0.05); po <- max(diff(ro) * pad, 0.05)
  gx <- seq(ro[1] - po, ro[2] + po, length.out = n); gy <- seq(rl[1] - pl, rl[2] + pl, length.out = n)
  g <- expand.grid(lon = gx, lat = gy)
  d <- outer(g$lat, lat, "-")^2 + (outer(g$lon, lon, "-") * cos(mean(lat) * base::pi / 180))^2
  w <- 1 / pmax(d, 1e-10)^(power / 2)
  g$value <- as.vector((w %*% val) / rowSums(w))
  list(grid = g, dx = diff(gx[1:2]), dy = diff(gy[1:2]), x = gx, y = gy,
       z = matrix(g$value, nrow = n, ncol = n))
}

# --------------------------------------------------------- driver analysis
# Builds an analysis table for the ML driver engine.
#   level = "sample"       : one row per test sample, response = inside (0/1) or EQR
#   level = "station_year" : PI / EQR per station-year with mean drivers
#   level = "year"         : annual PI / EQR with mean drivers
build_driver_table <- function(points, eqr_samples, env_df, drivers, level = "station_year",
                               response = "PI", add_season = TRUE) {
  if (is.null(env_df) || !length(drivers)) return(NULL)
  env_df <- fill_station(ensure_temporal_columns(env_df))
  if (!".row_id" %in% names(env_df)) env_df$.row_id <- seq_len(nrow(env_df))
  if (response == "PI") {
    if (is.null(points)) return(NULL)
    base <- points[points$valid %in% TRUE, c(".row_id", "inside"), drop = FALSE]
    names(base)[2] <- "y"; base$y <- as.numeric(base$y)
  } else {
    if (is.null(eqr_samples)) return(NULL)
    base <- eqr_samples[is.finite(eqr_samples$EQR), c(".row_id", "EQR"), drop = FALSE]
    names(base)[2] <- "y"
  }
  keep <- intersect(c(".row_id", "Station", "Year", "Month", drivers), names(env_df))
  d <- merge(base, env_df[, keep, drop = FALSE], by = ".row_id")
  d <- d[stats::complete.cases(d[, intersect(drivers, names(d)), drop = FALSE]), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  if (level == "sample") {
    out <- d
    if (add_season && "Month" %in% names(out)) {
      out$Season_sin <- sin(2 * base::pi * out$Month / 12); out$Season_cos <- cos(2 * base::pi * out$Month / 12)
    }
  } else {
    by <- if (level == "year") "Year" else c("Station", "Year")
    by <- intersect(by, names(d)); if (!length(by)) return(NULL)
    out <- d %>% dplyr::group_by(dplyr::across(dplyr::all_of(by))) %>%
      dplyr::summarise(n = dplyr::n(), y = mean(y, na.rm = TRUE),
                       dplyr::across(dplyr::all_of(intersect(drivers, names(d))), ~ mean(.x, na.rm = TRUE)),
                       .groups = "drop") %>% as.data.frame()
    out <- out[out$n >= 3, , drop = FALSE]
  }
  out
}

driver_model <- function(tab, drivers, model = "rf", folds = 5, ntree = 500) {
  drivers <- intersect(drivers, names(tab))
  tab <- tab[stats::complete.cases(tab[, c("y", drivers)]), , drop = FALSE]
  if (nrow(tab) < 15 || length(drivers) < 1) return(list(error = "Not enough complete rows (need at least 15) to fit a driver model."))
  binary <- all(tab$y %in% c(0, 1))
  X <- tab[, drivers, drop = FALSE]; y <- tab$y
  use_rf <- model == "rf" && has_pkg("randomForest")
  if (model == "rf" && !use_rf) model <- "gam"
  # k-fold cross-validated performance
  set.seed(2024); fid <- sample(rep(seq_len(folds), length.out = nrow(tab))); pred <- rep(NA_real_, nrow(tab))
  fit_fun <- function(Xtr, ytr) {
    if (use_rf) {
      if (binary) randomForest::randomForest(x = Xtr, y = factor(ytr, levels = c(0, 1)), ntree = ntree)
      else randomForest::randomForest(x = Xtr, y = ytr, ntree = ntree)
    } else {
      fml <- stats::as.formula(paste("y ~", paste(vapply(drivers, function(v) {
        if (length(unique(Xtr[[v]])) > 8) sprintf("s(`%s`, k = 4)", v) else sprintf("`%s`", v)
      }, character(1)), collapse = " + ")))
      dd <- cbind(y = ytr, Xtr)
      if (has_pkg("mgcv")) mgcv::gam(fml, data = dd, family = if (binary) stats::binomial() else stats::gaussian(), method = "REML")
      else stats::glm(stats::as.formula(paste("y ~", paste(sprintf("`%s`", drivers), collapse = "+"))), data = dd,
                      family = if (binary) stats::binomial() else stats::gaussian())
    }
  }
  pred_fun <- function(m, Xn) {
    if (use_rf) { if (binary) stats::predict(m, Xn, type = "prob")[, "1"] else stats::predict(m, Xn) }
    else as.numeric(stats::predict(m, newdata = Xn, type = "response"))
  }
  for (f in seq_len(folds)) {
    tr <- fid != f
    m <- tryCatch(fit_fun(X[tr, , drop = FALSE], y[tr]), error = function(e) NULL)
    if (!is.null(m)) pred[!tr] <- tryCatch(pred_fun(m, X[!tr, , drop = FALSE]), error = function(e) NA)
  }
  perf <- if (binary) {
    auc <- tryCatch({ r <- rank(pred); n1 <- sum(y == 1); n0 <- sum(y == 0)
      (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }, error = function(e) NA_real_)
    list(type = "classification", AUC = auc, Accuracy = mean((pred > 0.5) == (y == 1), na.rm = TRUE))
  } else {
    ss_res <- sum((y - pred)^2, na.rm = TRUE); ss_tot <- sum((y - mean(y))^2)
    list(type = "regression", R2 = 1 - ss_res / ss_tot, RMSE = sqrt(mean((y - pred)^2, na.rm = TRUE)))
  }
  full <- fit_fun(X, y)
  # permutation importance (model-agnostic, on the full model)
  base_pred <- pred_fun(full, X)
  loss <- function(p) if (binary) mean((y - p)^2) else mean((y - p)^2)
  base_loss <- loss(base_pred); set.seed(99)
  imp <- vapply(drivers, function(v) {
    mean(vapply(1:5, function(r) { Xp <- X; Xp[[v]] <- sample(Xp[[v]]); loss(pred_fun(full, Xp)) - base_loss }, numeric(1)))
  }, numeric(1))
  imp_rel <- pmax(imp, 0); imp_rel <- if (sum(imp_rel) > 0) 100 * imp_rel / sum(imp_rel) else imp_rel
  # partial dependence + direction (Spearman) + simple threshold estimate
  pdp <- lapply(drivers, function(v) {
    grid <- stats::quantile(X[[v]], seq(0.02, 0.98, length.out = 25), names = FALSE, na.rm = TRUE)
    yhat <- vapply(grid, function(g) { Xg <- X; Xg[[v]] <- g; mean(pred_fun(full, Xg), na.rm = TRUE) }, numeric(1))
    data.frame(driver = v, x = grid, yhat = yhat)
  })
  pdp <- do.call(rbind, pdp)
  dir <- vapply(drivers, function(v) suppressWarnings(stats::cor(X[[v]], y, method = "spearman", use = "complete.obs")), numeric(1))
  thr <- vapply(drivers, function(v) {
    p <- pdp[pdp$driver == v, ]; if (nrow(p) < 5) return(NA_real_)
    s <- abs(diff(stats::filter(p$yhat, rep(1 / 3, 3), sides = 2))); s[!is.finite(s)] <- 0
    if (max(s) <= 0) NA_real_ else p$x[which.max(s) + 1]
  }, numeric(1))
  importance <- data.frame(Driver = drivers, Importance = round(imp_rel, 1),
                           Spearman_rho = round(dir, 3),
                           Effect = ifelse(dir > 0.1, "Positive", ifelse(dir < -0.1, "Negative", "Weak / non-monotonic")),
                           Threshold_est = signif(thr, 4), stringsAsFactors = FALSE)
  importance <- importance[order(-importance$Importance), ]
  list(model = if (use_rf) "Random Forest" else if (has_pkg("mgcv")) "Generalised Additive Model" else "GLM",
       binary = binary, performance = perf, importance = importance, pdp = pdp, n = nrow(tab),
       observed = y, predicted = pred, fit = full)
}

# ------------------------------------------------- policy knowledge base
POLICY_REGIONS <- c(
  "North Sea / Wadden Sea (OSPAR, EU MSFD & WFD)" = "northsea",
  "Baltic Sea (HELCOM BSAP, EU MSFD & WFD)"       = "baltic",
  "Mediterranean Sea (UNEP-MAP Barcelona Convention, EU MSFD)" = "med",
  "Black Sea (Bucharest Convention, EU MSFD)"     = "black",
  "NE Atlantic / other EU waters (MSFD & WFD)"    = "eu",
  "Non-EU / global (generic ecosystem-based management)" = "global")

POLICY_FRAMEWORKS <- list(
  northsea = "OSPAR Strategy 2030 and Eutrophication Common Procedure; EU MSFD Descriptors D1, D4, D5; EU WFD coastal-water status; EU Nitrates and Urban Waste Water Treatment Directives; Trilateral Wadden Sea Plan.",
  baltic = "HELCOM Baltic Sea Action Plan (2021 update) incl. Maximum Allowable Inputs and Country Allocated Reduction Targets; EU MSFD D1/D4/D5; EU WFD; HELCOM pelagic habitat and zooplankton mean-size-total-stock indicators.",
  med = "Barcelona Convention Ecosystem Approach (EcAp) - Ecological Objectives EO1 (biodiversity) and EO5 (eutrophication) under IMAP; EU MSFD; land-based sources (LBS) protocol.",
  black = "Bucharest Convention and Black Sea Strategic Action Plan; EU MSFD; Danube River Basin Management Plan nutrient measures (ICPDR).",
  eu = "EU MSFD (D1, D4, D5, D7); EU WFD; Nitrates Directive; recast Urban Waste Water Treatment Directive; Nature Restoration Regulation; EU Biodiversity Strategy for 2030.",
  global = "Ecosystem-based management, the Kunming-Montreal Global Biodiversity Framework (Targets 2, 3, 7, 8) and SDG 14 (14.1 nutrient pollution, 14.2 ecosystem resilience, 14.3 acidification)."
)

POLICY_KB <- list(
  list(pattern = "temp|sst", pressure = "Ocean warming",
       up = c("Treat warming as a non-negotiable background pressure: reduce the local, manageable pressures (nutrients, fishing, habitat loss) that interact with it.",
              "Re-evaluate reference conditions periodically (shifting baselines); document whether reference periods pre-date major warming.",
              "Protect and connect thermal refugia through MPA networks; include plankton-based indicators in climate-adaptation monitoring.",
              "Track phenology (bloom timing) and warm-water indicator taxa alongside PI / EQR."),
       down = c("Investigate cold anomalies / upwelling changes; maintain long-term monitoring to separate variability from trend.")),
  list(pattern = "din|nitr|no3|no2|nh4|ammon|tn$|^tn_|total.?n", pressure = "Nitrogen enrichment (eutrophication)",
       up = c("Reduce riverine and atmospheric N loads: enforce Nitrates-Directive action programmes, catchment nutrient budgets and fertiliser limits.",
              "Upgrade wastewater treatment (tertiary N removal) at major point sources.",
              "Restore wetlands, riparian buffers and floodplains as nutrient sinks.",
              "Set or tighten winter DIN target values for the assessed water body."),
       down = c("Confirm nutrient reductions are effective; watch for N limitation shifting phytoplankton composition (e.g. towards N-fixers).")),
  list(pattern = "dip|phos|po4|tp$|^tp_|total.?p", pressure = "Phosphorus enrichment (eutrophication)",
       up = c("Reduce P from wastewater (chemical P stripping) and agricultural run-off (manure management, erosion control).",
              "Address legacy P in sediments where internal loading is suspected.",
              "Balance N and P reductions - single-nutrient strategies can shift limitation and community composition."),
       down = c("Monitor N:P stoichiometry; P reductions without N reductions may favour non-siliceous / harmful taxa.")),
  list(pattern = "sil|sio|si_", pressure = "Silicate availability (Si:N balance)",
       up = c("No direct management needed; track Si:N ratio as a diatom-supporting signal."),
       down = c("Low Si relative to N favours non-diatom (incl. harmful) taxa: prioritise N reductions to restore Si:N balance; review river damming / Si retention.")),
  list(pattern = "chl|chloro", pressure = "Phytoplankton biomass (eutrophication symptom)",
       up = c("Treat elevated chlorophyll as a direct eutrophication effect: link to nutrient-reduction measures above.",
              "Intensify harmful-algal-bloom (HAB) monitoring and early-warning in the growing season.",
              "Use 90th-percentile growing-season chlorophyll as an assessment metric consistent with OSPAR / HELCOM practice."),
       down = c("Check whether reduced biomass reflects oligotrophication, increased grazing, light limitation or sampling changes.")),
  list(pattern = "oxy|o2|do_", pressure = "Oxygen conditions",
       up = c("Improved oxygen - maintain current measures."),
       down = c("Low / declining oxygen indicates organic loading or stratification: reduce nutrient and organic loads, monitor bottom-water O2 at high frequency.",
                "Flag areas approaching hypoxia (< 2 mg/L) for priority action and benthic-pelagic coupling studies.")),
  list(pattern = "sal", pressure = "Salinity / hydrological regime",
       up = c("Rising salinity may reflect reduced freshwater discharge or altered inflows - coordinate with river basin water-allocation planning.",
              "Watch for range expansion of marine / neritic taxa."),
       down = c("Falling salinity indicates increased freshwater discharge (precipitation, river regulation): consider flow management, and expect nutrient loads to co-vary.",
                "Account for salinity gradients when setting type-specific reference conditions.")),
  list(pattern = "secchi|light|par$|kd", pressure = "Water transparency / light climate",
       up = c("Increasing transparency - maintain measures; check for oligotrophication."),
       down = c("Reduced transparency: control sediment resuspension (dredging, trawling, coastal works), and reduce eutrophication-driven turbidity.")),
  list(pattern = "turb|spm|tss", pressure = "Turbidity / suspended matter",
       up = c("Regulate dredging and disposal, sand extraction and bottom-trawling intensity; apply sediment-management plans."),
       down = c("Reduced turbidity - maintain current management.")),
  list(pattern = "ph$|^ph|ph_|pco2|alk", pressure = "Carbonate chemistry / acidification",
       up = c("Rising pH is uncommon - verify data quality and check for intense photosynthetic activity (bloom conditions)."),
       down = c("Declining pH: include carbonate-system monitoring (pH, pCO2, alkalinity); reduce local stressors to build resilience; report under SDG 14.3.")),
  list(pattern = "wind|nao|mld|strat", pressure = "Physical forcing / stratification",
       up = c("Climatic forcing is not directly manageable: use it as a covariate when interpreting PI / EQR and avoid attributing its effects to local pressures."),
       down = c("Climatic forcing is not directly manageable: use it as a covariate when interpreting PI / EQR."))
)

policy_recommendations <- function(importance, change_tab = NULL, region = "eu", perf = NULL, top_n = 5) {
  if (is.null(importance) || !nrow(importance)) return(NULL)
  imp <- utils::head(importance[importance$Importance > 0, , drop = FALSE], top_n)
  if (!nrow(imp)) imp <- utils::head(importance, top_n)
  skill <- if (is.null(perf)) NA_real_ else (perf$R2 %||% (perf$AUC - 0.5) * 2)
  confidence <- if (!is.finite(skill)) "Low" else if (skill > 0.5) "High" else if (skill > 0.2) "Moderate" else "Low"
  recs <- lapply(seq_len(nrow(imp)), function(i) {
    v <- imp$Driver[i]
    kb <- Filter(function(e) grepl(e$pattern, v, ignore.case = TRUE), POLICY_KB)
    change <- NA_real_; dirn <- NA_character_
    if (!is.null(change_tab) && nrow(change_tab) && v %in% change_tab$Variable) {
      r <- change_tab[change_tab$Variable == v, ][1, ]
      change <- r$Cliffs_delta
      dirn <- if (is.finite(change) && change > 0.147) "up" else if (is.finite(change) && change < -0.147) "down" else "stable"
    }
    if (is.na(dirn)) dirn <- if (isTRUE(imp$Spearman_rho[i] < 0)) "up" else "down"
    measures <- if (length(kb)) {
      m <- if (dirn == "stable") c(kb[[1]]$up[1], kb[[1]]$down[1]) else kb[[1]][[dirn]]
      m
    } else c("No specific rule for this variable: treat it as a candidate driver, verify mechanistically, and include it in targeted monitoring.")
    list(driver = v, pressure = if (length(kb)) kb[[1]]$pressure else "Unclassified driver",
         importance = imp$Importance[i], effect = imp$Effect[i], rho = imp$Spearman_rho[i],
         change = change, direction = dirn, threshold = imp$Threshold_est[i], measures = measures)
  })
  list(recommendations = recs, framework = POLICY_FRAMEWORKS[[region]] %||% POLICY_FRAMEWORKS$eu,
       confidence = confidence, skill = skill)
}

# ------------------------------------------------------- small formatters
fmt <- function(x, d = 3) {
  x <- suppressWarnings(as.numeric(x)); out <- formatC(x, format = "f", digits = d)
  out[!is.finite(x)] <- "n/a"; out
}
fmt_p <- function(p) ifelse(!is.finite(p), "n/a", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))

#############################################################################
#  v4.1 ENGINE UPGRADES
#  - Mann-Kendall with Hamed & Rao (1998) correction for serial correlation
#  - Seasonal Kendall test (Hirsch et al. 1982) for monthly series
#  - Benjamini-Hochberg adjustment across groups in trend tables
#  - Seasonal-coverage check and season-adjusted (re-weighted) PI
#  - Reference-period stability diagnostics
#  - Statistical power / minimum detectable change of the PI
#  - Rule-based insight engine that reads all results and ranks key findings
#############################################################################

.mann_kendall_basic <- mann_kendall

# Hamed & Rao (1998): inflate var(S) by the effective sample size implied by the
# significant autocorrelation of the ranks of the de-trended series.
mann_kendall <- function(x, t = seq_along(x), correct_autocorr = TRUE) {
  res <- .mann_kendall_basic(x, t)
  res$p_raw <- res$p; res$autocorr_factor <- 1
  ok <- is.finite(x) & is.finite(t); n <- sum(ok)
  if (!correct_autocorr || n < 8 || !is.finite(res$S)) return(res)
  xx <- x[ok]; tt <- t[ok]; o <- order(tt); xx <- xx[o]; tt <- tt[o]
  resid <- xx - res$sen * tt
  ac <- tryCatch(stats::acf(rank(resid), lag.max = n - 1, plot = FALSE)$acf[-1], error = function(e) numeric(0))
  if (!length(ac)) return(res)
  k <- seq_along(ac); sig <- abs(ac) > stats::qnorm(0.975) / sqrt(n)
  fac <- 1 + 2 / (n * (n - 1) * (n - 2)) * sum(((n - k) * (n - k - 1) * (n - k - 2) * ac)[sig])
  fac <- max(1, fac)
  if (fac > 1) {
    ties <- table(xx); ties <- ties[ties > 1]
    varS <- (n * (n - 1) * (2 * n + 5) - sum(ties * (ties - 1) * (2 * ties + 5))) / 18 * fac
    S <- res$S; Z <- if (S > 0) (S - 1) / sqrt(varS) else if (S < 0) (S + 1) / sqrt(varS) else 0
    res$Z <- Z; res$p <- 2 * stats::pnorm(-abs(Z)); res$autocorr_factor <- fac
    res$trend <- if (res$p < 0.05) (if (S > 0) "Significant increase" else "Significant decrease")
                 else if (res$p < 0.10) (if (S > 0) "Weak increase (p<0.10)" else "Weak decrease (p<0.10)")
                 else "No significant trend"
  }
  res
}

# Seasonal Kendall test: S and var(S) summed over seasons (e.g. months)
seasonal_kendall <- function(x, t, season) {
  ok <- is.finite(x) & is.finite(t) & !is.na(season); x <- x[ok]; t <- t[ok]; season <- season[ok]
  S <- 0; V <- 0; slopes <- numeric(0); used <- 0
  for (s in unique(season)) {
    xi <- x[season == s]; ti <- t[season == s]; n <- length(xi); if (n < 3) next
    o <- order(ti); xi <- xi[o]; ti <- ti[o]; used <- used + 1
    for (i in 1:(n - 1)) {
      d <- sign(xi[(i + 1):n] - xi[i]); S <- S + sum(d)
      dt <- ti[(i + 1):n] - ti[i]; slopes <- c(slopes, ((xi[(i + 1):n] - xi[i]) / dt)[dt != 0])
    }
    ties <- table(xi); ties <- ties[ties > 1]
    V <- V + (n * (n - 1) * (2 * n + 5) - sum(ties * (ties - 1) * (2 * ties + 5))) / 18
  }
  if (V <= 0 || used < 2) return(list(S = NA, Z = NA, p = NA, sen = NA, seasons = used, trend = "Insufficient data"))
  Z <- if (S > 0) (S - 1) / sqrt(V) else if (S < 0) (S + 1) / sqrt(V) else 0
  p <- 2 * stats::pnorm(-abs(Z)); sen <- stats::median(slopes)
  list(S = S, Z = Z, p = p, sen = sen, seasons = used,
       trend = if (p < 0.05) (if (S > 0) "Significant increase" else "Significant decrease") else if (p < 0.1) (if (S > 0) "Weak increase (p<0.10)" else "Weak decrease (p<0.10)") else "No significant trend")
}

.trend_table_basic <- trend_table
trend_table <- function(df, value, time, group = NULL) {
  out <- .trend_table_basic(df, value, time, group)
  if (!nrow(out)) return(out)
  grp <- if (is.null(group)) list(all = df) else split(df, df[[group]])
  out$`MK p (no autocorr. correction)` <- signif(vapply(names(grp), function(g) {
    r <- mann_kendall(grp[[g]][[value]], grp[[g]][[time]]); r$p_raw %||% r$p }, numeric(1))[out$Group], 4)
  out$`Autocorr. factor` <- signif(vapply(names(grp), function(g) mann_kendall(grp[[g]][[value]], grp[[g]][[time]])$autocorr_factor %||% 1, numeric(1))[out$Group], 3)
  if (nrow(out) > 1) out$`MK p (BH-adjusted)` <- signif(stats::p.adjust(out$`MK p-value`, "BH"), 4)
  out
}

# ------------------------------------------------- seasonal coverage & adjusted PI
season_shares <- function(months) {
  s <- season_of(months); tb <- table(factor(s, levels = c("Winter", "Spring", "Summer", "Autumn")))
  tb / max(1, sum(tb))
}
season_coverage <- function(ref_months, test_months) {
  r <- table(factor(season_of(ref_months), levels = c("Winter", "Spring", "Summer", "Autumn")))
  t <- table(factor(season_of(test_months), levels = c("Winter", "Spring", "Summer", "Autumn")))
  if (sum(r) < 8 || sum(t) < 8) return(NULL)
  m <- rbind(Reference = r, Test = t); m <- m[, colSums(m) > 0, drop = FALSE]
  ch <- suppressWarnings(stats::chisq.test(m))
  V <- sqrt(unname(ch$statistic) / (sum(m) * (min(dim(m)) - 1)))
  list(table = m, shares = prop.table(m, 1), p = ch$p.value, cramers_v = V,
       mismatch = is.finite(ch$p.value) && ch$p.value < 0.05 && V > 0.1)
}
# Re-weights Test observations so their seasonal mix matches the reference period
season_adjusted_pi <- function(points, ref_months) {
  d <- points[points$valid %in% TRUE & !is.na(points$Month), , drop = FALSE]
  if (nrow(d) < 10) return(NULL)
  rs <- season_shares(ref_months); ts <- season_shares(d$Month)
  s <- as.character(season_of(d$Month))
  w <- as.numeric(rs[s] / ts[s]); w[!is.finite(w)] <- 0
  if (sum(w) <= 0) return(NULL)
  pi_adj <- sum(w * d$inside) / sum(w); n_eff <- sum(w)^2 / sum(w^2)
  ci <- wilson_ci(pi_adj * n_eff, n_eff)
  list(PI = pi_adj, lower = ci$lower, upper = ci$upper, n_eff = n_eff, PI_raw = mean(d$inside))
}

# ------------------------------------------------- reference stability
reference_stability <- function(ref_proc, p1, p2) {
  if (is.null(ref_proc) || !"Year" %in% names(ref_proc)) return(NULL)
  a <- stats::aggregate(cbind(y1, y2) ~ Year, ref_proc, stats::median)
  if (nrow(a) < 5) return(list(n_years = nrow(a), stable = NA, text = "Fewer than 5 reference years - stability cannot be tested."))
  m1 <- mann_kendall(a$y1, a$Year); m2 <- mann_kendall(a$y2, a$Year)
  unstable <- c(if (is.finite(m1$p) && m1$p < 0.05) p1, if (is.finite(m2$p) && m2$p < 0.05) p2)
  list(n_years = nrow(a), annual = a, mk1 = m1, mk2 = m2, stable = !length(unstable), unstable = unstable,
       text = if (length(unstable)) sprintf("The reference period itself shows a significant trend in %s - it may not represent a stable baseline.", paste(unstable, collapse = " and "))
              else "No significant trend within the reference period: it behaves as a stable baseline.")
}

# ------------------------------------------------- power analysis
# Minimum detectable PI (below p0) for n observations, two-sided alpha, given power
pi_min_detectable <- function(n, p0, alpha = 0.05, power = 0.8) {
  if (!is.finite(n) || n < 5) return(NA_real_)
  za <- stats::qnorm(1 - alpha / 2); zb <- stats::qnorm(power)
  f <- function(p1) za * sqrt(p0 * (1 - p0)) + zb * sqrt(p1 * (1 - p1)) - sqrt(n) * (p0 - p1)
  if (f(1e-6) > 0) return(NA_real_)
  stats::uniroot(f, c(1e-6, p0 - 1e-9))$root
}
pi_power <- function(n, p0, p1, alpha = 0.05) {
  za <- stats::qnorm(1 - alpha / 2)
  se0 <- sqrt(p0 * (1 - p0) / n); se1 <- sqrt(p1 * (1 - p1) / n)
  stats::pnorm((abs(p0 - p1) - za * se0) / se1)
}

# ------------------------------------------------- parameter-pair advisor
# Screens pairs of candidate indicators: builds a peeled envelope (coverage = p)
# for each pair and ranks them by the departure of the Test data (|PI - p|),
# penalising pairs with little data or strongly collinear parameters.
suggest_parameter_pairs <- function(ref, test, vars, p = 0.9, bg = 0.001, max_vars = 10, max_n = 1500) {
  vars <- utils::head(intersect(vars, intersect(names(ref), names(test))), max_vars)
  if (length(vars) < 2) return(NULL)
  set.seed(17)
  sub <- function(d) if (nrow(d) > max_n) d[sample(nrow(d), max_n), , drop = FALSE] else d
  ref <- sub(ref); test <- sub(test)
  pr <- utils::combn(vars, 2)
  rows <- lapply(seq_len(ncol(pr)), function(j) {
    a <- pr[1, j]; b <- pr[2, j]
    rx <- log(suppressWarnings(as.numeric(ref[[a]])) + bg); ry <- log(suppressWarnings(as.numeric(ref[[b]])) + bg)
    tx <- log(suppressWarnings(as.numeric(test[[a]])) + bg); ty <- log(suppressWarnings(as.numeric(test[[b]])) + bg)
    okr <- is.finite(rx) & is.finite(ry); okt <- is.finite(tx) & is.finite(ty)
    if (sum(okr) < 20 || sum(okt) < 20) return(NULL)
    e <- tryCatch(envelope_pi(rx[okr], ry[okr], tx[okt], ty[okt], p, "peel"), error = function(e) NULL); if (is.null(e)) return(NULL)
    k <- sum(e$inside[okt]); n <- sum(okt); bp <- stats::binom.test(k, n, p)$p.value
    r <- suppressWarnings(stats::cor(rx[okr], ry[okr], method = "spearman"))
    data.frame(Parameter_1 = a, Parameter_2 = b, PI = k / n, Departure = p - k / n, Binomial_p = bp,
               n_ref = sum(okr), n_test = n, Spearman_r_ref = r,
               Score = abs(p - k / n) * (1 - 0.5 * abs(r)) * min(1, sqrt(n / 100)), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows); if (is.null(out)) return(NULL)
  out <- out[order(-out$Score), ]
  num <- vapply(out, is.numeric, logical(1)); out[num] <- lapply(out[num], function(z) signif(z, 3))
  out$Binomial_p <- fmt_p(out$Binomial_p)
  rownames(out) <- NULL; out
}

# ------------------------------------------------- insight engine
# ctx: list(res, annual_pi, station_pi, eqr, stations, coverage, adj, stability,
#           mdc, ml, shift, outlier_rate, n_ref_years)
generate_insights <- function(ctx) {
  ins <- list(); add <- function(level, area, title, text, tab = NULL, score = 1)
    ins[[length(ins) + 1]] <<- data.frame(level = level, area = area, title = title, text = text, tab = tab %||% "", score = score, stringsAsFactors = FALSE)
  r <- ctx$res
  if (!is.null(r)) {
    st <- pi_status(r$PI)
    sig <- is.finite(r$binom_p) && r$binom_p < 0.05
    poor <- st %in% c("Moderate", "Poor", "Degraded")
    add(if (sig && r$PI < r$p && poor) "alert" else if (sig && r$PI < r$p) "warning" else if (sig) "info" else "success", "PI",
        sprintf("PI = %.3f (%s)", r$PI, st),
        sprintf("%.0f%% of Test observations lie inside the reference envelope (expected %.0f%%; binomial p %s).%s", 100 * r$PI, 100 * r$p, fmt_p(r$binom_p),
                if (r$expansion == "clip") " With the convex-hull envelope, PI = p is not the no-change expectation; see Diagnostics." else ""),
        "piei", if (sig) 9 else 4)
  }
  if (!is.null(ctx$annual_pi) && nrow(ctx$annual_pi) >= 6) {
    mk <- mann_kendall(ctx$annual_pi$PI, ctx$annual_pi$Year)
    if (is.finite(mk$p) && mk$p < 0.05)
      add(if (mk$sen < 0) "alert" else "success", "Trend", sprintf("PI %s over time", if (mk$sen < 0) "is declining" else "is improving"),
          sprintf("Sen's slope %+.4f per year (%+.1f points per decade), Mann-Kendall p %s after correcting for autocorrelation (factor %.2f).",
                  mk$sen, 1000 * mk$sen, fmt_p(mk$p), mk$autocorr_factor), "piei", 8)
    else add("info", "Trend", "No significant PI trend", sprintf("Annual PI shows no monotonic trend (p %s).", fmt_p(mk$p)), "piei", 2)
    pt <- pettitt_test(ctx$annual_pi$PI, ctx$annual_pi$Year)
    if (is.finite(pt$p) && pt$p < 0.05)
      add("alert", "Trend", sprintf("Possible regime shift around %s", pt$time),
          sprintf("Pettitt test p %s: mean PI %.3f before vs %.3f after.", fmt_p(pt$p), pt$before, pt$after), "environment", 7)
  }
  if (!is.null(ctx$coverage) && isTRUE(ctx$coverage$mismatch)) {
    sh <- round(100 * ctx$coverage$shares, 0)
    add("warning", "Sampling", "Seasonal sampling differs between Reference and Test",
        sprintf("Chi-square p %s, Cramer's V %.2f. %s Compare with the season-adjusted PI%s.", fmt_p(ctx$coverage$p), ctx$coverage$cramers_v,
                paste(sprintf("%s: %s%% vs %s%%", colnames(sh), sh[1, ], sh[2, ]), collapse = "; "),
                if (!is.null(ctx$adj)) sprintf(" (%.3f vs raw %.3f)", ctx$adj$PI, ctx$adj$PI_raw) else ""), "piei", 7)
  }
  if (!is.null(ctx$stability) && isFALSE(ctx$stability$stable))
    add("warning", "Reference", "Reference period is not stable", ctx$stability$text, "piei", 6)
  if (!is.null(ctx$mdc) && is.finite(ctx$mdc) && !is.null(r))
    add(if ((r$p - ctx$mdc) > 0.1) "warning" else "info", "Power", sprintf("Detectable change: PI below %.3f", ctx$mdc),
        sprintf("With %d Test observations, a drop of the PI from %.2f to %.3f is detectable with 80%% power (alpha 0.05). Smaller changes may go unnoticed%s.",
                r$n, r$p, ctx$mdc, if ((r$p - ctx$mdc) > 0.1) " - consider more samples" else ""), "piei", 3)
  sp <- ctx$station_pi
  if (!is.null(sp) && nrow(sp) >= 3 && !is.null(r)) {
    low <- sp$Station[sp$PI_upper < r$PI]
    if (length(low)) add("alert", "Spatial", sprintf("%d station(s) clearly below the overall PI", length(low)),
                         sprintf("Confidence intervals entirely below the pooled PI: %s.", paste(utils::head(low, 8), collapse = ", ")), "spatial", 6)
  }
  e <- ctx$eqr$assess
  if (!is.null(e)) {
    add(if (e$class %in% c("Moderate", "Poor", "Bad")) "alert" else "success", "EQR",
        sprintf("%s EQR = %.3f: %s status", if (e$mode == "standard") "Standard" else "Bi-directional", e$eqr, e$class),
        sprintf("95%% CI %.3f-%.3f; %.0f%% of bootstrap draws fall in this class. Indicator %s (%+.0f%%).", e$ci[1], e$ci[2], 100 * e$confidence, tolower(e$direction), e$deviation_pct),
        "eqr", if (e$class %in% c("Moderate", "Poor", "Bad")) 8 else 4)
    if (e$confidence < 0.7) add("warning", "EQR", "Status class is uncertain",
                                sprintf("Only %.0f%% of bootstrap draws fall in the assigned class - report class probabilities rather than one class.", 100 * e$confidence), "eqr", 5)
    rec <- eqr_recommendation(ctx$eqr$spec$metric %||% "shannon")
    if (rec$mode != e$mode) add("warning", "EQR", "EQR concept differs from the recommendation", rec$text, "eqr", 4)
  }
  if (!is.null(ctx$stations) && any(is.finite(ctx$stations$agreement))) {
    ag <- mean(ctx$stations$agreement >= 0.75, na.rm = TRUE)
    if (ag < 0.5) add("warning", "Synthesis", "PI and EQR disagree at many stations",
                      sprintf("Only %.0f%% of stations are in equivalent or adjacent classes. The two indices capture different aspects of change - interpret them jointly.", 100 * ag), "spatial", 4)
  }
  if (!is.null(ctx$shift) && nrow(ctx$shift)) {
    big <- ctx$shift[is.finite(ctx$shift$Wilcoxon_p_adj) & ctx$shift$Wilcoxon_p_adj < 0.05 & abs(ctx$shift$Cliffs_delta) >= 0.474, ]
    if (nrow(big)) add("info", "Analytics", sprintf("%d variable(s) shifted strongly", nrow(big)),
                       paste(sprintf("%s %s (delta %.2f)", big$Variable, ifelse(big$Cliffs_delta > 0, "up", "down"), big$Cliffs_delta), collapse = "; "), "advanced", 5)
  }
  if (!is.null(ctx$outlier_rate) && is.finite(ctx$outlier_rate) && ctx$outlier_rate > 0.05)
    add("warning", "Data quality", sprintf("%.0f%% of values flagged as outliers", 100 * ctx$outlier_rate),
        "Inspect them under Data > Quality & Outliers before final interpretation (log-IQR is recommended for abundances).", "data_quality", 4)
  if (!is.null(ctx$ml)) {
    pf <- ctx$ml$performance; skill <- if (pf$type == "regression") pf$R2 else (pf$AUC - 0.5) * 2
    add(if (is.finite(skill) && skill > 0.3) "info" else "warning", "Drivers", sprintf("Top driver: %s", ctx$ml$importance$Driver[1]),
        sprintf("%s explains the response with cross-validated %s; top drivers: %s.", ctx$ml$model,
                if (pf$type == "regression") sprintf("R2 = %.2f", pf$R2) else sprintf("AUC = %.2f", pf$AUC),
                paste(sprintf("%s (%s)", utils::head(ctx$ml$importance$Driver, 3), tolower(utils::head(ctx$ml$importance$Effect, 3))), collapse = ", ")), "environment", 5)
  }
  if (!length(ins)) return(NULL)
  out <- do.call(rbind, ins)
  lvl <- c(alert = 4, warning = 3, info = 2, success = 1)
  out[order(-lvl[out$level], -out$score), ]
}

#############################################################################
#  USER INTERFACE
#############################################################################

# ---------------------------------------------------------------- theme
app_theme <- bs_theme(
  version = 5,
  bg = "#06121e", fg = "#e3eefb",
  primary = "#00c2ff", secondary = "#16324c", success = "#2ee6a6",
  info = "#4cc9f0", warning = "#ffb703", danger = "#ff4d6d",
  base_font = font_collection(font_google("Inter", local = FALSE), "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
  heading_font = font_collection(font_google("Exo 2", local = FALSE), "Segoe UI", "Roboto", "Arial", "sans-serif"),
  code_font = font_collection(font_google("JetBrains Mono", local = FALSE), "Consolas", "Menlo", "monospace"),
  "border-radius" = "0.7rem", "card-border-radius" = "0.9rem",
  "navbar-bg" = "#041019"
)

app_css <- "
:root { --pi-accent:#00c2ff; --pi-accent2:#2ee6a6; --pi-glass:rgba(13,35,56,.72); --pi-line:rgba(0,194,255,.18); }
body { background: radial-gradient(1200px 600px at 10% -10%, #0b2a44 0%, #06121e 55%) fixed; }
.navbar { border-bottom: 1px solid var(--pi-line); position: relative; z-index: 1040; }
.navbar .dropdown-menu { z-index: 1060; background:#0b2236; border:1px solid var(--pi-line); box-shadow:0 12px 30px rgba(0,0,0,.5); }
.navbar .dropdown-item { color:#d8e8f8; } .navbar .dropdown-item:hover, .navbar .dropdown-item.active { background:rgba(0,194,255,.15); color:#fff; }
.navbar-brand { font-family:'Exo 2','Segoe UI',sans-serif; font-weight: 700; letter-spacing: .5px; }
.navbar-brand .brand-dot { display:inline-block; width:10px; height:10px; border-radius:50%;
  background: linear-gradient(135deg,#00c2ff,#2ee6a6); box-shadow:0 0 12px #00c2ff; margin-right:8px; }
.card { background: var(--pi-glass); border: 1px solid var(--pi-line); box-shadow: 0 8px 30px rgba(0,0,0,.25); }
.card-header { background: linear-gradient(90deg, rgba(0,194,255,.10), rgba(46,230,166,.04));
  border-bottom: 1px solid var(--pi-line); font-family:'Exo 2','Segoe UI',sans-serif; font-weight:600; }
.card-header .sub { display:block; font-family:Inter,'Segoe UI',sans-serif; font-weight:400; font-size:.78rem; color:#8fb3d1; }
.nav-underline .nav-link.active { color: var(--pi-accent) !important; border-bottom-color: var(--pi-accent) !important; }
.bslib-sidebar-layout > .sidebar { background: linear-gradient(180deg,#071a2b,#06121e); border-right:1px solid var(--pi-line); }
.sidebar .accordion-button { font-family:'Exo 2','Segoe UI',sans-serif; font-weight:600; padding:.55rem .8rem; }
.sidebar .accordion-body { padding:.6rem .7rem; }
.sidebar .form-group, .sidebar .shiny-input-container { margin-bottom:.45rem; }
.sidebar label { font-size:.82rem; color:#a9c6df; }
.btn-run { width:100%; font-weight:700; letter-spacing:.4px; padding:.7rem; border:none;
  background: linear-gradient(90deg,#00c2ff,#2ee6a6); color:#03121e; box-shadow:0 0 18px rgba(0,194,255,.35); }
.btn-run:hover { filter: brightness(1.1); color:#000; }
.status-pill { display:inline-block; padding:.12rem .55rem; border-radius:999px; font-size:.72rem; margin:2px 2px 0 0;
  border:1px solid var(--pi-line); background:rgba(255,255,255,.04); }
.status-ok { color:#2ee6a6; border-color:rgba(46,230,166,.45); }
.status-no { color:#ff8fa3; border-color:rgba(255,77,109,.45); }
.kpi-row { display:grid; grid-template-columns: repeat(auto-fit, minmax(170px,1fr)); gap:.8rem; margin-bottom:.8rem; }
.kpi { background: linear-gradient(145deg, rgba(0,194,255,.12), rgba(6,18,30,.6)); border:1px solid var(--pi-line);
  border-radius:.9rem; padding:.8rem 1rem; position:relative; overflow:hidden; }
.kpi .kpi-label { font-size:.72rem; text-transform:uppercase; letter-spacing:1px; color:#8fb3d1; }
.kpi .kpi-value { font-family:'Exo 2','Segoe UI',sans-serif; font-size:1.65rem; font-weight:700; line-height:1.2; }
.kpi .kpi-sub { font-size:.75rem; color:#a9c6df; }
.kpi::after { content:''; position:absolute; right:-30px; top:-30px; width:90px; height:90px; border-radius:50%;
  background: radial-gradient(circle, rgba(46,230,166,.18), transparent 70%); }
.explain { margin-top:.6rem; padding:.75rem 1rem; border-left:3px solid var(--pi-accent2); border-radius:.5rem;
  background: rgba(46,230,166,.06); font-size:.88rem; color:#cfe3f5; }
.explain b { color:#7ff0c9; }
.explain .ex-title { font-family:'Exo 2','Segoe UI',sans-serif; font-weight:600; color:#2ee6a6; margin-bottom:.25rem; font-size:.8rem; text-transform:uppercase; letter-spacing:1px; }
.ctrl-bar { display:flex; flex-wrap:wrap; gap:.6rem; align-items:flex-end; }
.ctrl-bar .shiny-input-container { margin-bottom:0; min-width:150px; }
.rec-card { border:1px solid var(--pi-line); border-radius:.8rem; padding:1rem; margin-bottom:.8rem; background:rgba(6,18,30,.55); }
.rec-card h5 { font-family:'Exo 2','Segoe UI',sans-serif; margin:0 0 .3rem 0; }
.badge-soft { padding:.2rem .55rem; border-radius:999px; font-size:.72rem; border:1px solid var(--pi-line); margin-right:.3rem; }
.mode-banner { padding:.6rem .9rem; border-radius:.6rem; font-size:.86rem; }
.mode-std { background:rgba(31,120,255,.12); border:1px solid rgba(31,120,255,.45); }
.mode-bi  { background:rgba(255,183,3,.10); border:1px solid rgba(255,183,3,.45); }
.mode-warn { background:rgba(255,77,109,.10); border:1px solid rgba(255,77,109,.5); }
.seg .radio-inline, .seg .form-check-inline { margin-right:0; }
.seg .shiny-options-group { display:flex !important; flex-direction:row; flex-wrap:nowrap; border:1px solid var(--pi-line); border-radius:.6rem; overflow:hidden; width:max-content; }
.seg label.radio-inline { display:inline-flex !important; margin:0 !important; padding:0 !important; }
.seg label > span { background:rgba(255,255,255,.03); color:#a9c6df; }
.seg .form-check { padding:0; margin:0; }
.seg .form-check-input { display:none; }
.seg .form-check-label { padding:.45rem 1rem; cursor:pointer; font-weight:600; }
.seg .form-check-input:checked + .form-check-label, .seg input:checked + span { background:linear-gradient(90deg,#00c2ff,#2ee6a6); color:#03121e; }
.seg label > input { display:none; } .seg label > span { display:inline-block; padding:.45rem 1rem; cursor:pointer; font-weight:600; }
.dataTables_wrapper { font-size:.84rem; }
.dt-buttons .btn, .dt-buttons .dt-button { background:rgba(0,194,255,.12) !important; color:#cfe3f5 !important; border:1px solid var(--pi-line) !important;
  border-radius:.45rem !important; padding:.2rem .7rem !important; margin-right:.3rem; font-size:.78rem; text-decoration:none; }
.dataTables_filter input { background:#0b2236; color:#e3eefb; border:1px solid var(--pi-line); border-radius:.4rem; }
.shiny-notification { background:#0b2236; color:#e3eefb; border:1px solid rgba(0,194,255,.45); border-left:4px solid #2ee6a6;
  box-shadow:0 10px 30px rgba(0,0,0,.45); opacity:.97; font-size:.9rem; }
.shiny-notification-warning { border-left-color:#ffb703; } .shiny-notification-error { border-left-color:#ff4d6d; }
.shiny-notification-close { color:#a9c6df; }
.shiny-progress-notification .progress { height:6px; background:#16324c; } .shiny-progress-notification .progress-bar { background:linear-gradient(90deg,#00c2ff,#2ee6a6); }
table.dataTable tbody tr { background-color: transparent !important; }
.leaflet-container { background:#06121e; border-radius:.7rem; }
.leaflet-tooltip.st-label { background:rgba(4,16,25,.82); color:#e3eefb; border:1px solid rgba(0,194,255,.5); box-shadow:none; font-weight:600; }
/* ---------------------------------------------------------------- home */
.home-wrap { position:relative; overflow:hidden; border-radius:1.2rem; }
.home-hero { position:relative; min-height:78vh; padding:4.5rem 2.5rem 3rem; display:flex; flex-direction:column; justify-content:center;
  background: radial-gradient(900px 500px at 85% 20%, rgba(46,230,166,.18), transparent 60%),
              radial-gradient(800px 600px at 10% 90%, rgba(0,194,255,.22), transparent 60%),
              linear-gradient(180deg,#041422 0%, #072a47 60%, #0a3b5e 100%); }
.home-hero h1 { font-family:'Exo 2','Segoe UI',sans-serif; font-weight:800; font-size:clamp(2.2rem,5vw,4.2rem); line-height:1.05; margin:0;
  background: linear-gradient(90deg,#e3f6ff,#7fe7ff 40%,#2ee6a6); -webkit-background-clip:text; background-clip:text; color:transparent; }
.home-hero .tag { font-size:1.15rem; color:#b9d7ee; max-width:720px; margin:1rem 0 1.6rem; }
.home-hero .eyebrow { text-transform:uppercase; letter-spacing:3px; font-size:.78rem; color:#2ee6a6; margin-bottom:.8rem; }
.cta { padding:.85rem 1.8rem; border-radius:999px; font-weight:700; border:none; margin-right:.6rem; }
.cta-main { background:linear-gradient(90deg,#00c2ff,#2ee6a6); color:#03121e; box-shadow:0 0 28px rgba(0,194,255,.45); }
.cta-ghost { background:transparent; color:#e3eefb; border:1px solid rgba(227,238,251,.35); }
.bubble { position:absolute; border-radius:50%; background: radial-gradient(circle at 30% 30%, rgba(255,255,255,.55), rgba(0,194,255,.08) 60%, transparent 70%);
  animation: rise linear infinite; opacity:.55; pointer-events:none; }
@keyframes rise { from { transform: translateY(0) translateX(0); } to { transform: translateY(-110vh) translateX(40px); } }
.gallery { display:grid; grid-template-columns: repeat(6, 1fr); gap:.7rem; margin-top:2.2rem; }
.g-item { position:relative; border-radius:1rem; overflow:hidden; aspect-ratio: 1/1; border:1px solid rgba(255,255,255,.12);
  background: linear-gradient(135deg,#0b3a5c,#0d5c63); box-shadow:0 10px 30px rgba(0,0,0,.35); transition: transform .35s ease; }
.g-item:hover { transform: translateY(-6px) scale(1.02); }
.g-item img { width:100%; height:100%; object-fit:cover; filter:saturate(1.25) contrast(1.05); }
.g-item .cap { position:absolute; left:0; right:0; bottom:0; padding:.45rem .6rem; font-size:.74rem; color:#fff;
  background: linear-gradient(0deg, rgba(0,0,0,.75), transparent); }
.g-item.img-fallback::before { content:'\\1F9A0'; position:absolute; inset:0; display:flex; align-items:center; justify-content:center; font-size:3rem; }
.feat-grid { display:grid; grid-template-columns: repeat(auto-fit,minmax(230px,1fr)); gap:1rem; margin:2rem 0; }
.feat { padding:1.1rem 1.2rem; border-radius:1rem; background:var(--pi-glass); border:1px solid var(--pi-line); }
.feat i { color:#2ee6a6; font-size:1.3rem; } .feat h5 { font-family:'Exo 2','Segoe UI',sans-serif; margin:.5rem 0 .3rem; } .feat p { color:#a9c6df; font-size:.88rem; margin:0; }
.flow { display:flex; flex-wrap:wrap; gap:.5rem; align-items:center; margin:1rem 0 2rem; }
.flow .step { padding:.45rem .9rem; border-radius:999px; border:1px solid var(--pi-line); background:rgba(0,194,255,.08); font-size:.85rem; }
.flow .arrow { color:#2ee6a6; }
.credits { font-size:.72rem; color:#7d9bb5; margin-top:1rem; }
@media (max-width: 900px) { .gallery { grid-template-columns: repeat(3,1fr); } }
"

# ---------------------------------------------------------- v4.1 futuristic layer
app_css <- paste0(app_css, r"---(
body::before { content:''; position:fixed; inset:0; pointer-events:none; z-index:0;
  background-image: linear-gradient(rgba(0,194,255,.035) 1px, transparent 1px), linear-gradient(90deg, rgba(0,194,255,.035) 1px, transparent 1px);
  background-size: 46px 46px; mask-image: radial-gradient(ellipse at 50% 0%, #000 20%, transparent 75%); }
.navbar { background: rgba(4,16,25,.82) !important; backdrop-filter: blur(14px); }
.navbar .nav-link { position:relative; letter-spacing:.2px; }
.navbar .nav-link.active::after { content:''; position:absolute; left:12%; right:12%; bottom:2px; height:2px; border-radius:2px;
  background:linear-gradient(90deg,#00c2ff,#2ee6a6); box-shadow:0 0 12px #00c2ff; }
.card { backdrop-filter: blur(10px); transition: transform .25s ease, box-shadow .25s ease; }
.card::before { content:''; position:absolute; inset:0; border-radius:inherit; padding:1px; pointer-events:none;
  background: linear-gradient(135deg, rgba(0,194,255,.55), rgba(46,230,166,.12) 40%, rgba(255,107,154,.35));
  -webkit-mask: linear-gradient(#000 0 0) content-box, linear-gradient(#000 0 0); -webkit-mask-composite: xor; mask-composite: exclude;
  opacity:.28; transition: opacity .3s ease; }
.card:hover::before { opacity:.9; }
.card:hover { box-shadow: 0 12px 40px rgba(0,194,255,.10), 0 8px 30px rgba(0,0,0,.35); }
.kpi { transition: transform .25s ease, border-color .25s ease; backdrop-filter: blur(6px); }
.kpi:hover { transform: translateY(-3px); border-color: rgba(0,194,255,.55); }
.kpi .kpi-value { overflow-wrap:anywhere; text-shadow: 0 0 18px rgba(0,194,255,.35); font-variant-numeric: tabular-nums; }
.pipeline { display:flex; align-items:center; gap:.35rem; padding:.55rem 1.2rem; margin:0 0 .2rem 0; overflow-x:auto;
  border-bottom:1px solid var(--pi-line); background:linear-gradient(90deg, rgba(0,194,255,.06), rgba(46,230,166,.03), transparent); position:relative; z-index:1; }
.pipe-step { display:flex; align-items:center; gap:.4rem; text-decoration:none; color:#8fb3d1; font-size:.78rem; white-space:nowrap; padding:.15rem .55rem .15rem .2rem; border-radius:999px; }
.pipe-step:not(:last-of-type)::after { content:''; width:22px; height:1px; margin-left:.4rem; background:linear-gradient(90deg, var(--pi-line), transparent); }
.pipe-step:hover { background: rgba(0,194,255,.08); color:#e3eefb; }
.pipe-dot { width:22px; height:22px; border-radius:50%; display:inline-flex; align-items:center; justify-content:center; font-size:.68rem; font-weight:700;
  border:1px solid rgba(143,179,209,.35); }
.pipe-step.done { color:#d8f7ee; } .pipe-step.done .pipe-dot { background:linear-gradient(135deg,#00c2ff,#2ee6a6); color:#03121e; border:none; box-shadow:0 0 12px rgba(46,230,166,.55); }
.status-demo { color:#ffd166 !important; border-color:rgba(255,183,3,.6) !important; background:rgba(255,183,3,.08) !important; font-weight:700; letter-spacing:.4px; }
.import-log ul { margin:0; padding-left:1.1rem; font-size:.86rem; color:#cfe3f5; } .import-log li { margin:.15rem 0; }
.page-hero { padding:1.1rem 1.3rem; margin-bottom:.8rem; border-radius:1rem; border:1px solid var(--pi-line);
  background: radial-gradient(600px 200px at 90% 0%, rgba(46,230,166,.15), transparent 60%), linear-gradient(120deg, rgba(0,194,255,.14), rgba(6,18,30,.4)); }
.page-hero h2 { font-family:'Exo 2','Segoe UI',sans-serif; font-weight:800; margin:0; background:linear-gradient(90deg,#e3f6ff,#7fe7ff,#2ee6a6);
  -webkit-background-clip:text; background-clip:text; color:transparent; } .page-hero p { margin:.3rem 0 0; color:#a9c6df; }
.insight-grid { display:grid; grid-template-columns: repeat(auto-fill, minmax(320px, 1fr)); gap:.9rem; }
.insight { border-radius:1rem; padding:1rem 1.1rem; background:rgba(6,18,30,.6); border:1px solid var(--pi-line); position:relative; overflow:hidden; }
.insight::after { content:''; position:absolute; left:0; top:0; bottom:0; width:4px; }
.insight.alert::after { background:#ff4d6d; box-shadow:0 0 18px #ff4d6d; } .insight.warning::after { background:#ffb703; box-shadow:0 0 18px #ffb703; }
.insight.info::after { background:#00c2ff; box-shadow:0 0 18px #00c2ff; } .insight.success::after { background:#2ee6a6; box-shadow:0 0 18px #2ee6a6; }
.insight-head { display:flex; align-items:center; gap:.5rem; font-size:.75rem; text-transform:uppercase; letter-spacing:1.2px; color:#8fb3d1; }
.insight.alert .insight-head i { color:#ff4d6d; } .insight.warning .insight-head i { color:#ffb703; } .insight.info .insight-head i { color:#00c2ff; } .insight.success .insight-head i { color:#2ee6a6; }
.insight h5 { font-family:'Exo 2','Segoe UI',sans-serif; margin:.45rem 0 .3rem; } .insight p { font-size:.88rem; color:#cfe3f5; margin-bottom:.5rem; }
.insight-go { font-size:.8rem; color:#7fe7ff; text-decoration:none; } .insight-go:hover { color:#2ee6a6; }
#plankton-canvas { position:absolute; inset:0; width:100%; height:100%; z-index:0; }
.home-hero > *:not(canvas) { position:relative; z-index:1; }
.home-hero h1 { background-size: 200% auto; animation: shimmer 8s linear infinite; }
@keyframes shimmer { to { background-position: 200% center; } }
.scanline { position:absolute; left:0; right:0; height:120px; top:-120px; z-index:0; pointer-events:none;
  background: linear-gradient(180deg, transparent, rgba(0,194,255,.07), transparent); animation: scan 7s linear infinite; }
@keyframes scan { to { top: 100%; } }
.irs--shiny .irs-bar { background: linear-gradient(90deg,#00c2ff,#2ee6a6); border:none; }
.irs--shiny .irs-handle { border-color:#2ee6a6; box-shadow:0 0 10px rgba(46,230,166,.6); }
.form-check-input:checked { background-color:#2ee6a6; border-color:#2ee6a6; }
.selectize-input, .form-control, .form-select { background-color: rgba(11,34,54,.85) !important; border-color: rgba(0,194,255,.22) !important; }
.selectize-input.focus, .form-control:focus { box-shadow: 0 0 0 .2rem rgba(0,194,255,.18) !important; border-color:#00c2ff !important; }
@media (prefers-reduced-motion: reduce) { .home-hero h1, .scanline { animation:none; } }
)---")

app_js <- r"---(
// Drifting plankton network on the home page + count-up for KPI values
(function() {
  function startCanvas() {
    var c = document.getElementById('plankton-canvas'); if (!c || c.dataset.on) return; c.dataset.on = '1';
    var ctx = c.getContext('2d'), W, H, P = [], mouse = {x: -999, y: -999};
    var reduce = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    function size() { var r = c.getBoundingClientRect(); W = c.width = r.width; H = c.height = r.height; }
    size(); window.addEventListener('resize', size);
    var cols = ['0,194,255', '46,230,166', '127,231,255', '255,107,154'];
    for (var i = 0; i < 90; i++) P.push({x: Math.random() * W, y: Math.random() * H, vx: (Math.random() - .5) * .35, vy: -Math.random() * .3 - .05,
      r: Math.random() * 2.6 + .8, c: cols[Math.floor(Math.random() * cols.length)], k: Math.random() < .25 ? Math.floor(Math.random() * 3) + 3 : 0, a: Math.random() * 6.28});
    c.parentNode.addEventListener('mousemove', function(e) { var r = c.getBoundingClientRect(); mouse.x = e.clientX - r.left; mouse.y = e.clientY - r.top; });
    function shape(p) {
      ctx.beginPath();
      if (p.k) { for (var j = 0; j <= p.k; j++) { var t = p.a + j * 6.283 / p.k, R = p.r * 2.2; ctx.lineTo(p.x + R * Math.cos(t), p.y + R * Math.sin(t)); } }
      else ctx.arc(p.x, p.y, p.r, 0, 6.283);
    }
    function frame() {
      if (!document.body.contains(c)) return;
      ctx.clearRect(0, 0, W, H);
      for (var i = 0; i < P.length; i++) {
        var p = P[i]; p.x += p.vx; p.y += p.vy; p.a += .004;
        var dx = p.x - mouse.x, dy = p.y - mouse.y, d2 = dx * dx + dy * dy;
        if (d2 < 9000) { p.x += dx * .02; p.y += dy * .02; }
        if (p.y < -10) { p.y = H + 10; p.x = Math.random() * W; } if (p.x < -10) p.x = W + 10; if (p.x > W + 10) p.x = -10;
        for (var j = i + 1; j < P.length; j++) {
          var q = P[j], ex = p.x - q.x, ey = p.y - q.y, e2 = ex * ex + ey * ey;
          if (e2 < 9500) { ctx.strokeStyle = 'rgba(0,194,255,' + (0.12 * (1 - e2 / 9500)) + ')'; ctx.lineWidth = .7; ctx.beginPath(); ctx.moveTo(p.x, p.y); ctx.lineTo(q.x, q.y); ctx.stroke(); }
        }
        ctx.shadowBlur = 12; ctx.shadowColor = 'rgba(' + p.c + ',.9)';
        ctx.fillStyle = 'rgba(' + p.c + ',' + (p.k ? .55 : .8) + ')'; ctx.strokeStyle = 'rgba(' + p.c + ',.9)';
        shape(p); if (p.k) ctx.stroke(); else ctx.fill(); ctx.shadowBlur = 0;
      }
      if (!reduce) requestAnimationFrame(frame);
    }
    frame();
  }
  function countUp(el) {
    if (el.dataset.counted) return; var txt = el.textContent.trim(); var m = txt.match(/^([-+]?)([0-9][0-9,]*\.?[0-9]*)(.*)$/);
    if (!m) return; el.dataset.counted = '1';
    var target = parseFloat(m[2].replace(/,/g, '')), dec = (m[2].split('.')[1] || '').length, t0 = null, dur = 700;
    function step(ts) { if (!t0) t0 = ts; var f = Math.min(1, (ts - t0) / dur); f = 1 - Math.pow(1 - f, 3);
      el.textContent = m[1] + (target * f).toFixed(dec) + m[3]; if (f < 1) requestAnimationFrame(step); else el.textContent = txt; }
    requestAnimationFrame(step);
  }
  var obs = new MutationObserver(function() { startCanvas(); document.querySelectorAll('.kpi-value').forEach(countUp); });
  document.addEventListener('DOMContentLoaded', function() { startCanvas(); obs.observe(document.body, {childList: true, subtree: true}); });
})();
)---"

# ---------------------------------------------------------- helpers
card_head <- function(title, sub = NULL, ...) card_header(div(style = "display:flex;justify-content:space-between;align-items:center;gap:.5rem;",
  div(title, if (!is.null(sub)) tags$span(class = "sub", sub)), div(...)))

plot_card <- function(id, title, sub = NULL, height = "440px", explain = TRUE, type = "plotly", ...) {
  out <- switch(type,
    plotly = plotlyOutput(id, height = height),
    dt = DTOutput(id),
    leaflet = leafletOutput(id, height = height),
    ui = uiOutput(id))
  card(full_screen = TRUE, card_head(title, sub, ...),
       card_body(fillable = FALSE, out, if (explain) uiOutput(paste0(id, "_explain"))))
}

# ------------------------------------------------------- plankton images
PLANKTON_IMAGES <- list(
  list(file = "plankton_copepod.jpg",
       url = "https://s3.amazonaws.com/s3-east-testmedia-noaa.woc.noaa.gov/dam/Photos/legacy/pl23_expl0453.jpg",
       caption = "Copepod (Microsetella sp.)", credit = "NOAA Operation Deep Scope 2005, Dr M. Matz (public domain)"),
  list(file = "plankton_diatoms.jpg",
       url = "https://commons.wikimedia.org/wiki/Special:FilePath/Diatoms_through_the_microscope.jpg?width=640",
       caption = "Marine diatoms", credit = "Prof. G. T. Taylor, Stony Brook Univ. / NOAA Corps Collection (public domain)"),
  list(file = "plankton_noctiluca.jpg",
       url = "https://commons.wikimedia.org/wiki/Special:FilePath/Noctiluca_scintillans_varias.jpg?width=640",
       caption = "Noctiluca scintillans", credit = "M. A. Sampayo, Univ. Lisboa, via planktonnet.awi.de (CC BY 3.0)"),
  list(file = "plankton_zooplankton.jpg",
       url = "https://s3.amazonaws.com/s3-east-testmedia-noaa.woc.noaa.gov/dam/Photos/legacy/pl23_fish3258.jpg",
       caption = "Zooplankton - copepod", credit = "NOAA NMFS AFSC, M. Wilson & J. Clark (public domain)"),
  list(file = "plankton_dinoflagellates.jpg",
       url = "https://s3.amazonaws.com/s3-east-testmedia-noaa.woc.noaa.gov/dam/Photos/legacy/pl23_fis00813.jpg",
       caption = "Dinoflagellates (SEM)", credit = "NOAA Teacher at Sea, L. Kurth (public domain)"),
  list(file = "plankton_microplankton.jpg",
       url = "https://commons.wikimedia.org/wiki/Special:FilePath/Marine_microplankton.jpg?width=640",
       caption = "Marine microplankton", credit = "Wikimedia Commons, File:Marine_microplankton.jpg (CC BY-SA)")
)

plankton_src <- function(img) {
  # Local copies in ./www take priority (offline use); otherwise load from the web
  if (dir.exists("www") && file.exists(file.path("www", img$file))) img$file else img$url
}

create_homepage <- function() {
  gallery <- div(class = "gallery", lapply(PLANKTON_IMAGES, function(img) {
    div(class = "g-item",
        tags$img(src = plankton_src(img), alt = img$caption, loading = "lazy", referrerpolicy = "no-referrer",
                 onerror = "this.style.display='none'; this.parentNode.classList.add('img-fallback');"),
        div(class = "cap", img$caption))
  }))
  feats <- list(
    c("chart-area", "Plankton Index (PI-EI)", "Reference-envelope PI with exact per-point, per-station, per-year and per-season results and Wilson confidence intervals."),
    c("scale-balanced", "Standard or Bi-directional EQR", "Choose the EQR concept that fits your indicator; bootstrap uncertainty and class-membership probabilities."),
    c("flask", "Custom indicator ratios", "Build any ratio between indicator groups (A / B) and use it directly as the EQR metric."),
    c("magnifying-glass-chart", "Robust data QA", "Robust summaries, five outlier detectors and reversible outlier treatment."),
    c("diagram-project", "Advanced analytics", "Distribution shifts, PCA, Bray-Curtis ordination, clustering and correlations - with plain-language interpretation."),
    c("earth-europe", "Dynamic spatial analysis", "Points, bubbles, heatmaps, interpolated surfaces, clusters, labels and animated space-time maps."),
    c("brain", "AI / ML driver engine", "Random-forest / GAM driver attribution, partial dependence, change-points and policy guidance."),
    c("file-export", "Reports & exports", "One-click HTML, Word or PDF reports, Excel workbooks and GeoJSON / KML layers."),
    c("file-import", "Flexible import", "CSV / TXT / Excel / ODS / JSON / RDS / zip - encodings, delimiters, decimal commas, title rows and long format handled automatically."),
    c("wand-magic-sparkles", "Insight engine", "Automatically ranked findings: significance, autocorrelation-safe trends, regime shifts, sampling bias, power and uncertainty."),
    c("graduation-cap", "Learning Lab", "Interactive simulators that show how the PI, the two EQR concepts and trend tests behave - built for teaching.")
  )
  div(class = "home-wrap",
    div(class = "home-hero",
      tags$canvas(id = "plankton-canvas"), div(class = "scanline"),
      div(class = "eyebrow", "Marine ecological assessment platform  -  research & policy-support edition v4.1"),
      h1(HTML("Plankton Index of<br/>Ecological Integrity")),
      div(class = "tag", "Quantify how far today's plankton communities have drifted from reference conditions - in space, in time and in relation to their environmental drivers - and turn the evidence into management-ready reports."),
      div(actionButton("enter_platform", tagList(icon("rocket"), " Enter platform"), class = "cta cta-main"),
          actionButton("load_demo_home", tagList(icon("vial"), " Explore with demo data"), class = "cta cta-ghost")),
      gallery,
      div(class = "credits", "Images: ", paste(vapply(PLANKTON_IMAGES, function(i) paste0(i$caption, " - ", i$credit), ""), collapse = "  |  "),
          ". Images load from the web; place copies with the same file names in a ./www folder for offline use.")
    ),
    div(style = "padding: 1.5rem 2.5rem 2.5rem;",
      h3("Workflow", style = "font-family:'Exo 2','Segoe UI',sans-serif; margin-top:1rem;"),
      div(class = "flow", lapply(seq_along(c("Load data", "Quality & outliers", "Reference period", "PI-EI", "EQR", "Spatial", "Environment & drivers", "Report")), function(i) {
        lbl <- c("Load data", "Quality & outliers", "Reference period", "PI-EI", "EQR", "Spatial", "Environment & drivers", "Report")[i]
        tagList(span(class = "step", paste0(i, ". ", lbl)), if (i < 8) span(class = "arrow", icon("chevron-right")))
      })),
      div(class = "feat-grid", lapply(feats, function(f) div(class = "feat", icon(f[1]), h5(f[2]), p(f[3])))),
      p(style = "color:#7d9bb5; font-size:.8rem;",
        "Built on the reference-envelope Plankton Index approach used in OSPAR / HELCOM pelagic-habitat assessments and the EU Water Framework (2000/60/EC) and Marine Strategy Framework (2008/56/EC) Directives.")
    )
  )
}

# ---------------------------------------------------------- sidebar
create_sidebar <- function() {
  sidebar(
    id = "ctrl_sidebar", width = 310, open = "desktop",
    accordion(
      id = "side_acc", open = "Data", multiple = FALSE,
      accordion_panel("Data", icon = icon("database"),
        fileInput("ref_data", "Reference data", accept = ACCEPT_TYPES, placeholder = "none"),
        fileInput("test_data", "Test data", accept = ACCEPT_TYPES, placeholder = "none"),
        actionLink("load_demo", tagList(icon("vial"), " Load demo datasets")),
        div(style = "margin-top:.4rem;", uiOutput("data_status"))
      ),
      accordion_panel("Reference period", icon = icon("calendar"),
        selectInput("ref_mode", "Define the period by",
                    c("Slider range" = "slider", "Typing start & end year" = "typed",
                      "Choosing individual years" = "years", "Date window" = "dates")),
        conditionalPanel("input.ref_mode == 'slider'",
          sliderInput("ref_period_range", NULL, min = 1990, max = 2030, value = c(1990, 2030), step = 1, sep = "")),
        conditionalPanel("input.ref_mode == 'typed'",
          layout_columns(col_widths = c(6, 6),
            numericInput("ref_start_typed", "From", value = 1990, step = 1),
            numericInput("ref_end_typed", "To", value = 2030, step = 1))),
        conditionalPanel("input.ref_mode == 'years'",
          selectizeInput("ref_years_pick", NULL, choices = NULL, multiple = TRUE,
                         options = list(placeholder = "pick any years, e.g. 1995, 1998, 2001", plugins = list("remove_button")))),
        conditionalPanel("input.ref_mode == 'dates'",
          dateRangeInput("ref_dates", NULL, start = NULL, end = NULL)),
        uiOutput("ref_period_info")
      ),
      accordion_panel("PI parameters", icon = icon("sliders"),
        selectInput("param1", "Parameter 1 (x)", choices = NULL),
        selectInput("param2", "Parameter 2 (y)", choices = NULL),
        selectInput("param3", "Parameter 3 (optional)", choices = c("(none)" = "")),
        actionLink("suggest_pairs", tagList(icon("wand-magic-sparkles"), " Suggest informative parameter pairs")),
        conditionalPanel("input.param3 != ''",
          selectInput("p3_rule", "3-parameter rule",
                      c("Inside all three planes" = "all", "Inside at least 2 of 3 planes" = "majority",
                        "Report planes separately (PI uses P1-P2)" = "separate"))),
        layout_columns(col_widths = c(6, 6),
          numericInput("envelope_p", "Envelope p", value = 0.9, min = 0.5, max = 0.99, step = 0.01),
          numericInput("bg_conc", "Background conc.", value = 0.001, min = 0, step = 0.001)),
        selectInput("env_expansion", "Envelope construction",
                    c("Convex hull, clipped (v3 default)" = "clip", "Chi-square expansion" = "chisq",
                      "Hull peeling to p (coverage = p)" = "peel"))
      )
    ),
    actionButton("run_analysis", tagList(icon("play"), " Run analysis"), class = "btn-run"),
    uiOutput("run_status")
  )
}

# ---------------------------------------------------------- data pages
ACCEPT_TYPES <- c(".csv", ".txt", ".tsv", ".tab", ".dat", ".xlsx", ".xls", ".xlsm", ".ods", ".json", ".rds", ".rdata", ".gz", ".zip")

import_panel <- function() {
  nav_panel("Import & Mapping", value = "data_import", icon = icon("file-import"),
    layout_columns(col_widths = c(4, 8),
      div(
        card(card_head("Dataset", "Settings apply to the file uploaded in the sidebar",
                       selectInput("imp_target", NULL, c("Reference" = "ref", "Test" = "test"), width = "150px")),
          card_body(fillable = FALSE,
            div(class = "ctrl-bar",
              selectInput("imp_sheet", "Excel sheet", c("Auto (largest sheet)" = ""), width = "100%"),
              numericInput("imp_header", "Header row (0 = auto)", 0, 0, 200, 1, width = "48%"),
              selectInput("imp_delim", "Delimiter", c("Auto" = "auto", "Comma" = ",", "Semicolon" = ";", "Tab" = "\t", "Pipe" = "|", "Whitespace" = "whitespace"), width = "48%"),
              selectInput("imp_decimal", "Decimal mark", c("Auto" = "auto", "Point (3.14)" = ".", "Comma (3,14)" = ","), width = "48%"),
              selectInput("imp_encoding", "Encoding", c("Auto" = "auto", "UTF-8" = "UTF-8", "Latin-1 / Windows-1252" = "latin1", "UTF-16 LE" = "UTF-16LE", "UTF-16 BE" = "UTF-16BE"), width = "48%"),
              selectInput("imp_dl", "'detection limit' values", c("Half the limit" = "half", "The limit" = "limit", "Zero" = "zero", "Missing (NA)" = "na"), width = "100%"),
              selectInput("imp_layout", "Data layout", c("Wide: one column per taxon" = "wide", "Long: one row per sample x taxon" = "long"), width = "100%"),
              conditionalPanel("input.imp_layout == 'long'",
                div(class = "ctrl-bar", selectInput("imp_taxon", "Taxon column", NULL, width = "48%"), selectInput("imp_value", "Value column", NULL, width = "48%")))),
            actionButton("imp_reimport", tagList(icon("rotate"), " Re-import with these settings"), class = "btn-primary w-100", style = "margin-top:.5rem;"))),
        card(card_head("Column roles", "Tell the app which columns hold the sampling context"),
          card_body(fillable = FALSE,
            div(class = "ctrl-bar",
              lapply(names(ROLE_PATTERNS), function(r) selectInput(paste0("role_", r), r, c("(none)" = ""), width = "48%"))),
            actionButton("imp_apply_roles", tagList(icon("check"), " Apply column roles"), class = "btn-outline-info w-100")))),
      div(
        card(card_head("Import report", "What was detected and what was changed"), card_body(fillable = FALSE, uiOutput("imp_long_hint"), uiOutput("imp_report"))),
        card(card_head("Preview", "First 200 rows of the imported data"), card_body(fillable = FALSE, DTOutput("imp_preview"))))))
}

data_overview_panel <- function() {
  nav_panel("Data Overview", value = "data_overview", icon = icon("table"),
    navset_card_underline(id = "data_tabs",
      nav_panel("Summary",
        uiOutput("data_kpis"),
        card(card_head("Robust summary statistics", "Location, spread, shape and outlier counts per variable",
                       div(class = "ctrl-bar",
                           selectInput("summary_dataset", NULL, c("Reference" = "ref", "Test" = "test"), width = "140px"),
                           selectInput("summary_outlier_method", NULL, c("Tukey IQR" = "iqr", "log-IQR (abundances)" = "log_iqr",
                                                                        "Hampel / MAD" = "hampel", "Z-score" = "zscore"), width = "190px"))),
             card_body(fillable = FALSE, DTOutput("robust_summary_tbl"), uiOutput("robust_summary_tbl_explain")))),
      nav_panel("Sampling Coverage",
        layout_columns(col_widths = c(6, 6),
          plot_card("coverage_heatmap", "Samples per year and month", "Temporal coverage of each dataset", "420px"),
          plot_card("station_coverage", "Samples per station and year", "Spatio-temporal sampling effort", "420px")),
        plot_card("missing_plot", "Missing values", "Share of missing values per variable", "360px")),
      nav_panel("Distributions",
        card(card_head("Reference vs Test distributions", "Violin + box plot on a log scale for skewed data",
                       div(class = "ctrl-bar", selectInput("dist_var", NULL, choices = NULL, width = "200px"),
                           selectInput("dist_scale", NULL, c("Log10 scale" = "log", "Linear scale" = "linear"), width = "140px"))),
             card_body(fillable = FALSE, plotlyOutput("dist_plot", height = "460px"), uiOutput("dist_plot_explain")))),
      nav_panel("Data Preview",
        card(card_head("Data table", NULL, selectInput("preview_dataset", NULL, c("Reference (working copy)" = "ref", "Test (working copy)" = "test",
                                                                               "Reference (original upload)" = "ref_raw", "Test (original upload)" = "test_raw"), width = "230px")),
             card_body(fillable = FALSE, DTOutput("preview_tbl"))))
    )
  )
}

data_quality_panel <- function() {
  nav_panel("Quality & Outliers", value = "data_quality", icon = icon("shield-halved"),
    card(card_head("Outlier detection settings", "Detection never changes data; treatment creates a working copy you can revert"),
      card_body(fillable = FALSE, div(class = "ctrl-bar",
        selectInput("ol_dataset", "Dataset", c("Reference" = "ref", "Test" = "test"), width = "140px"),
        selectizeInput("ol_vars", "Variables", choices = NULL, multiple = TRUE, width = "380px",
                       options = list(plugins = list("remove_button"))),
        selectInput("ol_method", "Method", c("Tukey IQR fences" = "iqr", "log-IQR (abundance data)" = "log_iqr",
                                             "Hampel (median / MAD robust z)" = "hampel", "Z-score" = "zscore",
                                             "Robust multivariate (Mahalanobis, MCD)" = "mahalanobis"), width = "260px"),
        numericInput("ol_k", "Threshold k", value = 1.5, min = 0.5, max = 10, step = 0.5, width = "110px"),
        conditionalPanel("input.ol_method == 'mahalanobis'",
          numericInput("ol_alpha", "Chi-square quantile", value = 0.975, min = 0.9, max = 0.9999, step = 0.005, width = "150px"))
      ))),
    navset_card_underline(id = "ol_tabs",
      nav_panel("Detection",
        layout_columns(col_widths = c(7, 5),
          plot_card("outlier_plot", "Flagged values", "Standardised view: each point is one observation", "480px"),
          card(card_head("Flagged observations"), card_body(fillable = FALSE, DTOutput("outlier_tbl"))))),
      nav_panel("Treatment",
        card(card_head("Apply a treatment"),
          card_body(fillable = FALSE, div(class = "ctrl-bar",
            selectInput("ol_action", "Action", c("Winsorise to the fences" = "winsorize", "Remove affected rows" = "remove",
                                                 "Replace with the median" = "median", "Set to missing (NA)" = "na"), width = "240px"),
            actionButton("ol_apply", tagList(icon("wand-magic-sparkles"), " Apply to selected dataset"), class = "btn-primary"),
            actionButton("ol_revert", tagList(icon("rotate-left"), " Revert to original upload"), class = "btn-outline-warning")),
            uiOutput("ol_log"))),
        plot_card("ol_before_after", "Before / after treatment", "Original upload vs working copy for the chosen variable", "400px", explain = TRUE, type = "plotly",
                  selectInput("ol_ba_var", NULL, choices = NULL, width = "220px")))
    )
  )
}

# ---------------------------------------------------------- advanced analytics
advanced_panel <- function() {
  nav_panel("Analytics", value = "advanced", icon = icon("diagram-project"),
    card(card_head("Analysis variables", "Applies to every sub-tab"),
      card_body(fillable = FALSE, div(class = "ctrl-bar",
        selectizeInput("aa_vars", "Variables", choices = NULL, multiple = TRUE, width = "520px", options = list(plugins = list("remove_button"))),
        selectInput("aa_transform", "Transformation", c("log(x+1)" = "log1p", "Square root" = "sqrt", "None" = "none"), width = "150px")))),
    navset_card_underline(id = "aa_tabs",
      nav_panel("Distribution Shifts",
        layout_columns(col_widths = c(6, 6),
          plot_card("aa_shift_plot", "Effect sizes: Test vs Reference", "Cliff's delta with significance (BH-adjusted Wilcoxon)", "460px"),
          card(card_head("Shift statistics"), card_body(fillable = FALSE, DTOutput("aa_shift_tbl"))))),
      nav_panel("PCA Ordination",
        layout_columns(col_widths = c(7, 5),
          plot_card("aa_pca_plot", "PCA biplot", "Reference and Test samples in reduced space with 95% ellipses", "520px"),
          plot_card("aa_pca_loadings", "Variable loadings", "Contribution of variables to PC1 and PC2", "520px", explain = FALSE))),
      nav_panel("Community Structure",
        plot_card("aa_pcoa_plot", "Bray-Curtis PCoA", "Community composition (square-root transformed) with ANOSIM test", "520px")),
      nav_panel("Clustering",
        card(card_head("Settings", NULL, numericInput("aa_k", "Clusters (0 = automatic)", value = 0, min = 0, max = 10, width = "170px"))),
        layout_columns(col_widths = c(7, 5),
          plot_card("aa_cluster_plot", "k-means clusters", "Projected on the first two principal components", "480px"),
          plot_card("aa_sil_plot", "Choosing k", "Average silhouette width by number of clusters", "480px", explain = FALSE))),
      nav_panel("Correlations",
        card(card_head("Correlation matrix", "Cells marked with a dot are significant (p < 0.05)",
               div(class = "ctrl-bar",
                   selectInput("aa_cor_data", NULL, c("Reference" = "ref", "Test" = "test", "Difference (Test - Ref)" = "diff"), width = "200px"),
                   selectInput("aa_cor_method", NULL, c("Spearman" = "spearman", "Pearson" = "pearson", "Kendall" = "kendall"), width = "140px"))),
             card_body(fillable = FALSE, plotlyOutput("aa_cor_plot", height = "560px"), uiOutput("aa_cor_plot_explain")))),
      nav_panel("Temporal Dynamics",
        card(card_head("Variable", NULL, selectInput("aa_temporal_var", NULL, choices = NULL, width = "220px"))),
        layout_columns(col_widths = c(7, 5),
          plot_card("aa_temporal_plot", "Annual medians", "Median and inter-quartile range per year", "440px"),
          plot_card("aa_season_plot", "Seasonal climatology", "Monthly medians, Reference vs Test", "440px", explain = FALSE)))
    )
  )
}

# ---------------------------------------------------------- PI-EI
piei_panel <- function() {
  nav_panel("PI-EI", value = "piei", icon = icon("chart-area"),
    navset_card_underline(id = "pi_tabs",
      nav_panel("Summary",
        uiOutput("pi_kpis"),
        layout_columns(col_widths = c(5, 7),
          plot_card("pi_gauge", "PI status", NULL, "330px", explain = FALSE),
          card(card_head("Statistical summary"), card_body(fillable = FALSE, DTOutput("pi_stats_tbl"), uiOutput("pi_summary_explain"))))),
      nav_panel("Envelope Analysis",
        card(card_head("Display controls", "Contours show reference density; points are classified against the envelope"),
          card_body(fillable = FALSE, div(class = "ctrl-bar",
            input_switch("show_contours", "Density contours", TRUE),
            selectInput("contour_type", NULL, c("Filled contours" = "fill", "Contour lines" = "lines", "Smooth heatmap" = "heatmap"), width = "160px"),
            selectInput("contour_scale", NULL, c("Deep ocean" = "ocean", "Viridis" = "Viridis", "Plasma" = "Plasma", "Ice" = "ice",
                                                 "Teal" = "teal", "Greys" = "Greys"), width = "130px"),
            sliderInput("contour_opacity", "Contour opacity", 0, 1, 0.75, 0.05, width = "220px"),
            sliderInput("contour_levels", "Contour levels", 4, 30, 12, 1, width = "220px"),
            selectInput("test_colour_by", "Colour test points by", c("Inside / outside" = "inout", "Year" = "Year", "Season" = "Season", "Station" = "Station"), width = "190px"),
            input_switch("show_ref_points", "Reference points", TRUE),
            input_switch("show_envelope", "Envelope", TRUE),
            sliderInput("pt_size", "Point size", 3, 14, 7, 1, width = "200px")))),
        layout_columns(col_widths = c(9, 3),
          plot_card("envelope_plot", "Reference envelope with Test observations", "log-transformed parameter space (data units, nothing clipped)", "640px"),
          card(card_head("Envelope facts"), card_body(fillable = FALSE, uiOutput("envelope_facts")))),
        conditionalPanel("input.param3 != ''",
          layout_columns(col_widths = c(7, 5),
            plot_card("envelope_3d", "Three-parameter view", "Reference hull (mesh) and Test points in 3-D", "560px", explain = FALSE),
            card(card_head("Pairwise envelopes"), card_body(fillable = FALSE, DTOutput("pairwise_tbl"), uiOutput("pairwise_explain")))))),
      nav_panel("Trend Analysis",
        card(card_head("Trend settings", NULL),
          card_body(fillable = FALSE, div(class = "ctrl-bar",
            selectInput("trend_scale", "Time scale", c("Annual" = "annual", "Seasonal (by year)" = "season", "Monthly climatology" = "climatology",
                                                       "Monthly time series" = "monthly"), width = "200px"),
            selectInput("trend_smoother", "Trend line", c("Sen's slope (robust)" = "sen", "Linear model" = "lm", "LOESS" = "loess", "None" = "none"), width = "180px"),
            selectInput("trend_station", "Stations", c("All stations pooled" = "__all__"), width = "200px"),
            input_switch("trend_ci", "95% CI band", TRUE),
            input_switch("trend_points", "Sample size as point size", TRUE)))),
        plot_card("pi_trend_main", "PI through time", "Proportion of Test observations inside the reference envelope", "460px"),
        layout_columns(col_widths = c(6, 6),
          plot_card("pi_season_heat", "Season x Year PI", "Seasonal structure of the PI", "380px", explain = FALSE),
          plot_card("pi_decomp", "Monthly series decomposition", "STL decomposition (trend / seasonal / remainder)", "380px", explain = FALSE)),
        card(card_head("Trend statistics", "Mann-Kendall test, Sen's slope (95% CI) and linear model by scale"), card_body(fillable = FALSE, DTOutput("pi_trend_tbl")))),
      nav_panel("Station Variability",
        layout_columns(col_widths = c(5, 7),
          plot_card("pi_station_forest", "PI by station", "Point = PI, bar = 95% Wilson CI", "520px"),
          plot_card("pi_station_heat", "Station x Year PI", "Temporal variability per station", "520px", explain = FALSE)),
        plot_card("pi_station_small", "Station trajectories", "Annual PI per station with Sen trend", "520px", explain = FALSE),
        card(card_head("Per-station trend and variability"), card_body(fillable = FALSE, DTOutput("pi_station_tbl")))),
      nav_panel("Temporal Envelope Dynamics",
        card(card_head("Settings"), card_body(fillable = FALSE, div(class = "ctrl-bar",
          selectInput("ted_source", "Envelope built from", c("Test data, per period" = "test", "Reference data, per period" = "ref"), width = "220px"),
          selectInput("ted_group", "Period", c("Year" = "Year", "Season" = "Season", "Month" = "Month"), width = "140px"),
          selectInput("ted_station", "Stations", c("All stations pooled" = "__all__"), width = "200px")))),
        layout_columns(col_widths = c(7, 5),
          plot_card("ted_animation", "Animated envelope evolution", "Press play to step through periods; reference envelope stays fixed", "560px"),
          plot_card("ted_metrics", "Envelope metrics through time", "Area, centroid shift and PI per period", "560px", explain = FALSE))),
      nav_panel("Diagnostics",
        layout_columns(col_widths = c(6, 6),
          plot_card("pi_sensitivity", "Sensitivity to the envelope definition", "PI across envelope p and construction method", "420px"),
          plot_card("pi_bootstrap", "Bootstrap uncertainty", "Resampled PI (stations resampled as blocks)", "420px")),
        plot_card("pi_influence", "Leave-one-station-out influence", "Change in overall PI when each station is removed", "380px"),
        layout_columns(col_widths = c(4, 4, 4),
          plot_card("pi_coverage", "Seasonal sampling design", "Share of samples per season + season-adjusted PI", "340px"),
          plot_card("pi_refstab", "Reference-period stability", "Is the baseline itself drifting?", "340px"),
          plot_card("pi_power", "Statistical power", "Smallest PI drop detectable with 80% power", "340px")))
    )
  )
}

# ---------------------------------------------------------- EQR
eqr_panel <- function() {
  nav_panel("EQR", value = "eqr", icon = icon("scale-balanced"),
    card(card_head("EQR configuration", "Choose ONE concept - only the selected EQR is computed"),
      card_body(fillable = FALSE, 
        layout_columns(col_widths = c(4, 8),
          div(div(class = "seg", radioButtons("eqr_mode", NULL, c("Standard EQR" = "standard", "Bi-directional EQR" = "bidirectional"), inline = TRUE)),
              uiOutput("eqr_recommend")),
          div(class = "ctrl-bar",
            selectInput("eqr_metric", "Indicator metric", EQR_METRICS, width = "260px"),
            conditionalPanel("['shannon','simpson','evenness','richness','total_abund'].indexOf(input.eqr_metric) >= 0",
              selectizeInput("eqr_taxa", "Taxa / groups used", choices = NULL, multiple = TRUE, width = "360px", options = list(plugins = list("remove_button")))),
            conditionalPanel("input.eqr_metric == 'single'", selectInput("eqr_single", "Parameter", choices = NULL, width = "200px")),
            conditionalPanel("input.eqr_metric == 'ratio'", uiOutput("ratio_summary_inline")),
            selectInput("eqr_ref_stat", "Reference / test statistic", c("Median" = "median", "Mean" = "mean", "Geometric mean" = "geomean",
                                                                         "75th percentile" = "p75", "90th percentile" = "p90"), width = "190px"))),
        accordion(open = FALSE, accordion_panel("Advanced EQR settings", icon = icon("gear"),
          div(class = "ctrl-bar",
            conditionalPanel("input.eqr_mode == 'standard'", checkboxInput("eqr_cap", "Cap EQR at 1", TRUE)),
            conditionalPanel("input.eqr_mode == 'bidirectional'",
              selectInput("bidir_method", "Deviation scaling", c("Relative deviation from reference" = "relative",
                                                                  "Reference percentile (distribution-based)" = "percentile"), width = "280px"),
              conditionalPanel("input.bidir_method == 'relative'",
                numericInput("bidir_maxdev", "Deviation giving EQR = 0 (x reference)", 1, 0.1, 10, 0.1, width = "240px"))),
            numericInput("eqr_b1", "High / Good", 0.8, 0, 1, 0.01, width = "105px"),
            numericInput("eqr_b2", "Good / Moderate", 0.6, 0, 1, 0.01, width = "120px"),
            numericInput("eqr_b3", "Moderate / Poor", 0.4, 0, 1, 0.01, width = "120px"),
            numericInput("eqr_b4", "Poor / Bad", 0.2, 0, 1, 0.01, width = "100px"),
            numericInput("eqr_boot", "Bootstrap draws", 1000, 100, 10000, 100, width = "130px"),
            numericInput("eqr_min_n", "Min. samples per station", 3, 1, 50, 1, width = "160px")))),
        div(style = "margin-top:.6rem;", actionButton("compute_eqr", tagList(icon("calculator"), " Compute selected EQR"), class = "btn-primary"),
            span(style = "margin-left:.6rem; color:#8fb3d1; font-size:.85rem;", textOutput("eqr_status_text", inline = TRUE))))),
    navset_card_underline(id = "eqr_tabs",
      nav_panel("Ratio Builder",
        card(card_head("Compute a ratio between indicator parameters", "Ratio = (sum of group A + c) / (sum of group B + c)"),
          card_body(fillable = FALSE, div(class = "ctrl-bar",
            selectizeInput("rb_num", "Group A (numerator)", choices = NULL, multiple = TRUE, width = "300px", options = list(plugins = list("remove_button"))),
            selectizeInput("rb_den", "Group B (denominator)", choices = NULL, multiple = TRUE, width = "300px", options = list(plugins = list("remove_button"))),
            selectInput("rb_transform", "Output", c("Ratio A / B" = "none", "log10(A / B)" = "log10", "Proportion A / (A + B)" = "proportion"), width = "190px"),
            numericInput("rb_pseudo", "Constant c", 1, 0, 1e6, 1, width = "110px"),
            textInput("rb_name", "Column name", "Ratio_A_B", width = "160px")),
            div(style = "margin-top:.5rem;",
              actionButton("rb_use", tagList(icon("check"), " Use as EQR metric"), class = "btn-primary"),
              actionButton("rb_add", tagList(icon("plus"), " Add ratio column to both datasets"), class = "btn-outline-info")))),
        layout_columns(col_widths = c(6, 6),
          plot_card("rb_plot", "Ratio distributions", "Reference vs Test (log scale)", "400px"),
          plot_card("rb_time", "Ratio through time", "Annual medians with inter-quartile ranges", "400px", explain = FALSE))),
      nav_panel("Summary",
        uiOutput("eqr_kpis"),
        layout_columns(col_widths = c(5, 7),
          plot_card("eqr_gauge", "EQR with uncertainty", NULL, "330px", explain = FALSE),
          card(card_head("Interpretation"), card_body(fillable = FALSE, uiOutput("eqr_summary_explain"))))),
      nav_panel("Uncertainty",
        layout_columns(col_widths = c(7, 5),
          plot_card("eqr_boot_plot", "Bootstrap distribution of the EQR", "Coloured bands = status classes; dashed = 95% CI", "430px"),
          plot_card("eqr_class_prob", "Probability of each status class", "Confidence of class assignment", "430px", explain = FALSE)),
        plot_card("eqr_persample", "Per-sample EQR distribution", "Spread of EQR across individual Test samples", "360px")),
      nav_panel("Comparative Analysis",
        layout_columns(col_widths = c(6, 6),
          plot_card("eqr_compare_dist", "Indicator values", "Reference vs Test distributions", "440px", explain = FALSE),
          plot_card("eqr_compare_bar", "Reference vs Test with 95% CI", "Central values with bootstrap / percentile intervals", "440px")),
        card(card_head("Comparison table"), card_body(fillable = FALSE, DTOutput("eqr_compare_tbl")))),
      nav_panel("Station EQR",
        plot_card("eqr_station_forest", "EQR by station", "Point = EQR, bar = 95% bootstrap CI; colour = status class", "520px"),
        card(card_head("Station results"), card_body(fillable = FALSE, DTOutput("eqr_station_tbl")))),
      nav_panel("Temporal EQR",
        plot_card("eqr_annual_plot", "Annual EQR", "With 95% CI ribbon over status-class bands", "440px"),
        layout_columns(col_widths = c(7, 5),
          plot_card("eqr_station_year", "Station x Year EQR", NULL, "420px", explain = FALSE),
          card(card_head("EQR trend statistics"), card_body(fillable = FALSE, DTOutput("eqr_trend_tbl"))))),
      nav_panel("Management Interpretation", card(card_body(fillable = FALSE, uiOutput("eqr_management"))))
    )
  )
}

# ---------------------------------------------------------- spatial
spatial_panel <- function() {
  nav_panel("Spatial", value = "spatial", icon = icon("earth-europe"),
    navset_card_underline(id = "sp_tabs",
      nav_panel("Interactive Map",
        card(card_body(fillable = FALSE, div(class = "ctrl-bar",
          selectInput("sp_index", "Index", c("PI" = "PI", "PI lower 95% CI" = "PI_lower", "EQR" = "EQR", "EQR class confidence" = "Confidence",
                                             "Samples (n)" = "n", "PI-EQR agreement" = "agreement"), width = "170px"),
          selectInput("sp_display", "Display", c("Points" = "points", "Proportional bubbles" = "bubbles", "Heatmap" = "heatmap",
                                                 "Interpolated surface (IDW)" = "idw", "Surface + points" = "idw_points", "Clustered markers" = "cluster"), width = "200px"),
          selectInput("sp_basemap", "Basemap", c("Dark" = "CartoDB.DarkMatter", "Ocean" = "Esri.OceanBasemap", "Light" = "CartoDB.Positron",
                                                 "Satellite" = "Esri.WorldImagery", "Topographic" = "Esri.WorldTopoMap", "OpenStreetMap" = "OpenStreetMap"), width = "150px"),
          selectInput("sp_palette", "Palette", c("Viridis" = "viridis", "Magma" = "magma", "Plasma" = "plasma", "Inferno" = "inferno",
                                                 "Red-Yellow-Green" = "RdYlGn", "Spectral" = "Spectral", "Blues" = "Blues"), width = "150px"),
          selectInput("sp_year", "Period", c("All years" = "__all__"), width = "130px"),
          input_switch("sp_labels", "Station names", TRUE),
          input_switch("sp_show_ref", "Reference sites", FALSE)),
          accordion(open = FALSE, accordion_panel("More map options", icon = icon("sliders"),
            div(class = "ctrl-bar",
              sliderInput("sp_size", "Point size range", 2, 40, c(7, 22), 1, width = "200px"),
              sliderInput("sp_opacity", "Opacity", 0.1, 1, 0.85, 0.05, width = "160px"),
              sliderInput("sp_label_size", "Label size", 8, 20, 12, 1, width = "150px"),
              sliderInput("sp_idw_power", "IDW power", 1, 4, 2, 0.5, width = "150px"),
              sliderInput("sp_idw_res", "Surface resolution", 20, 120, 60, 10, width = "170px"),
              sliderInput("sp_heat_radius", "Heat radius", 10, 80, 35, 5, width = "150px"),
              input_switch("sp_legend", "Legend", TRUE), input_switch("sp_minimap", "Mini-map", FALSE),
              input_switch("sp_scalebar", "Scale bar", TRUE)))))),
        layout_columns(col_widths = c(9, 3),
          card(full_screen = TRUE, card_body(fillable = FALSE, leafletOutput("sp_map", height = "640px"))),
          card(card_head("Map summary"), card_body(fillable = FALSE, uiOutput("sp_map_explain"))))),
      nav_panel("Space-Time Animation",
        card(card_body(fillable = FALSE, div(class = "ctrl-bar",
          selectInput("anim_index", "Index", c("PI" = "PI", "EQR" = "EQR"), width = "120px"),
          selectInput("anim_step", "Time step", c("Year" = "Year", "Season of each year" = "SeasonYear"), width = "180px"),
          selectInput("anim_style", "Style", c("Neon glow (dark)" = "glow", "Density heat" = "density", "3-D globe" = "globe"), width = "170px"),
          selectInput("anim_map_style", "Map", c("Carto dark" = "carto-darkmatter", "Carto light" = "carto-positron", "OpenStreetMap" = "open-street-map"), width = "150px"),
          sliderInput("anim_speed", "Frame duration (ms)", 200, 2500, 900, 100, width = "200px")))),
        plot_card("sp_anim", "Evolution of the index in space and time", "Press play; hover for station details", "660px")),
      nav_panel("Station Dashboard",
        card(card_head("Station", NULL, selectInput("sp_station", NULL, choices = NULL, width = "220px"))),
        layout_columns(col_widths = c(8, 4),
          plot_card("sp_station_ts", "PI and EQR through time at this station", NULL, "420px", explain = FALSE),
          card(card_head("Station card"), card_body(fillable = FALSE, uiOutput("sp_station_card"))))),
      nav_panel("Spatial Statistics",
        uiOutput("sp_moran"),
        layout_columns(col_widths = c(6, 6),
          plot_card("sp_gi_plot", "Hot-spot analysis (Getis-Ord Gi*)", "Clusters of high (hot) or low (cold) index values", "440px"),
          plot_card("sp_gradient", "Spatial gradients", "Index against latitude and longitude", "440px", explain = FALSE))),
      nav_panel("Station Table & Exports",
        card(card_head("All stations", NULL,
               div(class = "ctrl-bar", downloadButton("dl_stations_csv", "CSV", class = "btn-sm btn-outline-info"),
                   downloadButton("dl_geojson", "GeoJSON", class = "btn-sm btn-outline-info"),
                   downloadButton("dl_kml", "KML", class = "btn-sm btn-outline-info"))),
             card_body(fillable = FALSE, DTOutput("sp_station_tbl"))))
    )
  )
}

# ---------------------------------------------------------- environment
environment_panel <- function() {
  nav_panel("Drivers", value = "environment", icon = icon("leaf"),
    card(card_head("Environmental data", "Select environmental variables for the Reference and Test sites"),
      card_body(fillable = FALSE, div(class = "ctrl-bar",
        selectInput("env_source", "Source", c("Columns in the loaded datasets" = "same", "Separate environmental files" = "upload"), width = "240px"),
        conditionalPanel("input.env_source == 'upload'",
          div(class = "ctrl-bar",
            fileInput("env_ref_file", "Reference-site environment", accept = ACCEPT_TYPES, width = "240px"),
            fileInput("env_test_file", "Test-site environment", accept = ACCEPT_TYPES, width = "240px"),
            selectInput("env_join", "Match to biology by", c("Station + Year + Month" = "sym", "Year + Month" = "ym", "Station + Year" = "sy", "Year" = "y"), width = "190px"))),
        selectizeInput("env_vars", "Environmental variables", choices = NULL, multiple = TRUE, width = "520px", options = list(plugins = list("remove_button")))))),
    navset_card_underline(id = "env_tabs",
      nav_panel("Site Comparison",
        plot_card("env_site_plot", "Reference vs Test site conditions", "Standardised distributions (z-scores on pooled data)", "460px"),
        card(card_head("Statistics"), card_body(fillable = FALSE, DTOutput("env_site_tbl")))),
      nav_panel("Period Comparison",
        card(card_body(fillable = FALSE, div(class = "ctrl-bar",
          selectInput("env_period_data", "Dataset", c("Test" = "test", "Reference" = "ref", "Reference + Test combined" = "both"), width = "220px"),
          sliderInput("env_periodA", "Period A", 1990, 2030, c(1990, 2000), 1, sep = "", width = "280px"),
          sliderInput("env_periodB", "Period B", 1990, 2030, c(2010, 2030), 1, sep = "", width = "280px")))),
        plot_card("env_period_plot", "Period A vs Period B", "Effect size (Cliff's delta) of change per variable", "420px"),
        card(card_head("Statistics"), card_body(fillable = FALSE, DTOutput("env_period_tbl")))),
      nav_panel("Trends & Anomalies",
        layout_columns(col_widths = c(7, 5),
          plot_card("env_anomaly", "Annual anomalies", "z-scores of annual medians (Reference + Test pooled)", "480px"),
          card(card_head("Variable", NULL, selectInput("env_ts_var", NULL, choices = NULL, width = "180px")),
               card_body(fillable = FALSE, plotlyOutput("env_ts", height = "400px"))))),
      nav_panel("AI / ML Driver Analysis",
        card(card_head("Model settings", "Which environmental conditions explain changes in ecological state?"),
          card_body(fillable = FALSE, div(class = "ctrl-bar",
            selectInput("ml_response", "Response", c("PI (inside envelope)" = "PI", "EQR (per sample)" = "EQR"), width = "190px"),
            selectInput("ml_level", "Unit of analysis", c("Station-year" = "station_year", "Year" = "year", "Individual sample" = "sample"), width = "180px"),
            selectInput("ml_model", "Model", c("Random Forest" = "rf", "Generalised Additive Model" = "gam"), width = "200px"),
            selectizeInput("ml_drivers", "Candidate drivers", choices = NULL, multiple = TRUE, width = "420px", options = list(plugins = list("remove_button"))),
            input_switch("ml_season", "Add seasonality terms", TRUE),
            numericInput("ml_trees", "Trees", 500, 100, 3000, 100, width = "100px"),
            actionButton("run_ml", tagList(icon("brain"), " Run driver analysis"), class = "btn-primary")))),
        uiOutput("ml_kpis"),
        layout_columns(col_widths = c(5, 7),
          plot_card("ml_importance", "Driver importance", "Permutation importance (% of total) and direction", "460px"),
          plot_card("ml_pdp", "Partial dependence", "Modelled response to each driver, others held at observed values", "460px", explain = FALSE)),
        layout_columns(col_widths = c(6, 6),
          plot_card("ml_obs_pred", "Cross-validated predictions", NULL, "400px", explain = FALSE),
          plot_card("ml_changepoint", "Change-point detection", "Pettitt test on annual series", "400px"))),
      nav_panel("Policy & Management",
        card(card_head("Regional context", NULL, selectInput("policy_region", NULL, POLICY_REGIONS, width = "420px")),
             card_body(fillable = FALSE, uiOutput("policy_cards"),
                       downloadButton("dl_policy", "Download policy brief (Markdown)", class = "btn-outline-info"))))
    )
  )
}

# ---------------------------------------------------------- reports
reports_panel <- function() {
  nav_panel("Reports", value = "reports", icon = icon("file-export"),
    layout_columns(col_widths = c(5, 7),
      card(card_head("Report builder", "Dynamic report assembled from the current results"),
        card_body(fillable = FALSE, 
          textInput("rep_title", "Title", "Plankton Index of Ecological Integrity - Assessment Report"),
          layout_columns(col_widths = c(6, 6), textInput("rep_author", "Author(s)", ""), textInput("rep_org", "Organisation", "")),
          selectInput("rep_format", "Format", c("HTML (interactive-ready, self-contained)" = "html", "Word (.docx)" = "docx", "PDF (requires LaTeX)" = "pdf")),
          checkboxGroupInput("rep_sections", "Sections",
            c("Executive summary" = "exec", "Data & quality control" = "data", "Advanced analytics" = "adv", "PI-EI results" = "pi",
              "EQR results" = "eqr", "Spatial results" = "spatial", "Environment & drivers" = "env", "Policy & management" = "policy",
              "Methods" = "methods", "Caveats & limitations" = "caveats"),
            selected = c("exec", "data", "adv", "pi", "eqr", "spatial", "env", "policy", "methods", "caveats")),
          layout_columns(col_widths = c(6, 6), checkboxInput("rep_figs", "Include figures", TRUE), checkboxInput("rep_tables", "Include tables", TRUE)),
          textAreaInput("rep_notes", "Additional notes for the report", rows = 3),
          downloadButton("dl_report", "Generate & download report", class = "btn-run"))),
      div(
        card(card_head("Data exports"),
          card_body(fillable = FALSE, div(class = "ctrl-bar",
            downloadButton("dl_excel", "All results (Excel)", class = "btn-outline-info"),
            downloadButton("dl_points", "Per-point PI (CSV)", class = "btn-outline-info"),
            downloadButton("dl_station_pi", "Station PI (CSV)", class = "btn-outline-info"),
            downloadButton("dl_station_eqr", "Station EQR (CSV)", class = "btn-outline-info"),
            downloadButton("dl_clean_ref", "Working reference data", class = "btn-outline-info"),
            downloadButton("dl_clean_test", "Working test data", class = "btn-outline-info")))),
        card(card_head("Live executive summary", "This is the summary the report will open with"), card_body(fillable = FALSE, uiOutput("report_preview")))))
  )
}

insights_panel <- function() {
  nav_panel("Insights", value = "insights", icon = icon("wand-magic-sparkles"),
    div(class = "page-hero", h2("Insight engine"), p("Ranked findings generated automatically from every module - read this first, then open the module behind each finding.")),
    uiOutput("insight_kpis"),
    card(card_head("Findings", "Ordered by severity and importance",
                   selectInput("insight_filter", NULL, c("All findings" = "all", "Alerts" = "alert", "Warnings" = "warning", "Information" = "info", "Positive" = "success"), width = "180px")),
         card_body(fillable = FALSE, uiOutput("insight_cards"))))
}

learning_lab_panel <- function() {
  nav_panel("Learning Lab", value = "learn", icon = icon("graduation-cap"),
    div(class = "page-hero", h2("Learning Lab"), p("Interactive simulators for teaching and for building intuition about the methods used in this platform.")),
    navset_card_underline(id = "lab_tabs",
      nav_panel("PI simulator",
        layout_columns(col_widths = c(3, 9),
          card(card_head("Scenario"), card_body(fillable = FALSE,
            sliderInput("lab_dx", "Shift of Test in parameter 1 (SD)", -3, 3, 0, 0.1),
            sliderInput("lab_dy", "Shift of Test in parameter 2 (SD)", -3, 3, 0, 0.1),
            sliderInput("lab_spread", "Spread of Test (x reference)", 0.5, 3, 1, 0.1),
            sliderInput("lab_rho", "Correlation between parameters", -0.9, 0.9, 0.4, 0.1),
            sliderInput("lab_nref", "Reference observations", 30, 1000, 200, 10),
            sliderInput("lab_ntest", "Test observations", 10, 1000, 150, 10),
            sliderInput("lab_p", "Envelope p", 0.5, 0.99, 0.9, 0.01),
            selectInput("lab_method", "Envelope construction", c("Hull peeling (coverage = p)" = "peel", "Convex hull, clipped" = "clip", "Chi-square expansion" = "chisq")),
            actionButton("lab_resample", tagList(icon("dice"), " New random sample"), class = "btn-primary w-100"))),
          div(uiOutput("lab_kpis"), card(card_body(fillable = FALSE, plotlyOutput("lab_plot", height = "520px"), uiOutput("lab_explain")))))),
      nav_panel("EQR concepts",
        layout_columns(col_widths = c(3, 9),
          card(card_head("Settings"), card_body(fillable = FALSE,
            sliderInput("lab_maxdev", "Relative deviation giving EQR = 0", 0.2, 3, 1, 0.1),
            sliderInput("lab_refsd", "Natural variability of the reference (log SD)", 0.1, 1.5, 0.5, 0.05))),
          card(card_body(fillable = FALSE, plotlyOutput("lab_eqr_plot", height = "520px"), uiOutput("lab_eqr_explain"))))),
      nav_panel("Trends & autocorrelation",
        layout_columns(col_widths = c(3, 9),
          card(card_head("Settings"), card_body(fillable = FALSE,
            sliderInput("lab_trend", "True trend per year", -0.2, 0.2, 0, 0.01),
            sliderInput("lab_phi", "Autocorrelation (AR1 phi)", 0, 0.9, 0.6, 0.05),
            sliderInput("lab_ts_n", "Number of years", 10, 60, 25, 1),
            actionButton("lab_ts_resample", tagList(icon("dice"), " New series"), class = "btn-primary w-100"))),
          card(card_body(fillable = FALSE, plotlyOutput("lab_ts_plot", height = "420px"), uiOutput("lab_ts_explain"))))))
  )
}

help_panels <- function() {
  list(
    nav_panel("Methods & Help", value = "help", icon = icon("circle-question"),
      card(card_body(fillable = FALSE, uiOutput("help_methods")))),
    nav_panel("Caveats & Limitations", value = "caveats", icon = icon("triangle-exclamation"),
      card(card_body(fillable = FALSE, uiOutput("help_caveats"))))
  )
}

ui <- page_navbar(
  id = "main_nav",
  title = tags$span(tags$span(class = "brand-dot"), "PI-EI Platform"),
  window_title = "PI-EI Platform v4.1",
  theme = app_theme,
  fillable = FALSE,
  sidebar = create_sidebar(),
  header = tagList(useShinyjs(), tags$head(tags$style(HTML(app_css)), tags$script(HTML(app_js))), uiOutput("pipeline_bar")),
  nav_panel("Home", value = "home", icon = icon("water"), create_homepage()),
  nav_menu("Data", icon = icon("database"), import_panel(), data_overview_panel(), data_quality_panel()),
  advanced_panel(),
  piei_panel(),
  eqr_panel(),
  spatial_panel(),
  environment_panel(),
  insights_panel(),
  reports_panel(),
  nav_spacer(),
  nav_menu("Learn & Help", icon = icon("graduation-cap"), align = "right", learning_lab_panel(), help_panels()[[1]], help_panels()[[2]])
)

#############################################################################
#  SHARED PLOT / UI HELPERS
#############################################################################
PL_FONT <- list(family = "Inter, Segoe UI, sans-serif", color = "#d8e8f8", size = 12)
PL_GRID <- "rgba(143,179,209,0.13)"
OCEAN_SCALE <- list(c(0, "rgba(6,18,30,0)"), c(0.15, "#0b3a5c"), c(0.4, "#0f6c8c"), c(0.65, "#18a6b8"), c(0.85, "#5fe0c8"), c(1, "#d9fff4"))
ICE_SCALE <- list(c(0, "rgba(6,18,30,0)"), c(0.3, "#1b3b6f"), c(0.6, "#4c8cd9"), c(1, "#e9f6ff"))
TEAL_SCALE <- list(c(0, "rgba(6,18,30,0)"), c(0.4, "#065a60"), c(0.75, "#16a596"), c(1, "#b7f5e6"))
COL_REF <- "#00c2ff"; COL_TEST <- "#ff6b9a"; COL_IN <- "#2ee6a6"; COL_OUT <- "#ff4d6d"

pl_layout <- function(p, title = NULL, xlab = NULL, ylab = NULL, xaxis = list(), yaxis = list(),
                      legend = list(orientation = "h", y = -0.18), ...) {
  ax <- function(t, extra) utils::modifyList(list(title = list(text = t), gridcolor = PL_GRID, zerolinecolor = PL_GRID,
                                                   linecolor = PL_GRID, tickfont = list(color = "#a9c6df")), extra)
  p %>% layout(
    title = if (!is.null(title)) list(text = title, font = list(family = "Exo 2", size = 15, color = "#e3eefb"), x = 0.02) else NULL,
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)", font = PL_FONT,
    xaxis = ax(xlab, xaxis), yaxis = ax(ylab, yaxis), legend = legend,
    hoverlabel = list(bgcolor = "#0b2236", bordercolor = "#00c2ff", font = list(color = "#e3eefb")),
    margin = list(t = if (is.null(title)) 20 else 50, r = 20, b = 60, l = 60), ...) %>%
    config(displaylogo = FALSE, toImageButtonOptions = list(format = "png", scale = 3, filename = "pi-ei-figure"))
}

empty_plot <- function(msg = "Run the analysis to see this figure.") {
  plotly_empty(type = "scatter", mode = "markers") %>%
    layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
           annotations = list(list(text = msg, showarrow = FALSE, x = 0.5, y = 0.5, xref = "paper", yref = "paper",
                                   font = list(color = "#8fb3d1", size = 14, family = "Inter")))) %>%
    config(displayModeBar = FALSE)
}

# A select input starts as "" in the browser (NULL only in tests), so a previous
# selection is kept only when it is still one of the valid choices.
keep_sel <- function(cur, choices, default = NULL) {
  vals <- unname(as.character(choices))
  cur <- as.character(cur %||% character(0)); cur <- cur[nzchar(cur) & cur %in% vals]
  if (length(cur)) cur[1] else (default %||% vals[1])
}
# log10 helpers: transform in R and draw on a linear axis (plotly bins and KDEs
# are computed in linear space, so a log *axis* empties histograms / violins)
use_log <- function(x) { x <- x[is.finite(x)]; length(x) > 2 && all(x > 0) && (max(x) / min(x)) > 50 }
log_ticks <- function(rng) {
  e <- seq(floor(rng[1]), ceiling(rng[2]))
  list(tickvals = e, ticktext = vapply(e, function(k) formatC(10^k, format = "fg", big.mark = ",", digits = 3), ""))
}

explain_box <- function(..., title = "What this shows") {
  div(class = "explain", div(class = "ex-title", icon("lightbulb"), " ", title), HTML(paste0(...)))
}
kpi <- function(label, value, sub = NULL, color = NULL) {
  div(class = "kpi", div(class = "kpi-label", label),
      div(class = "kpi-value", style = if (!is.null(color)) paste0("color:", color, ";"), value),
      if (!is.null(sub)) div(class = "kpi-sub", HTML(sub)))
}
dt_table <- function(df, page = 10, digits = 4, ...) {
  if (is.null(df) || !nrow(df)) return(DT::datatable(data.frame(Message = "No results yet"), rownames = FALSE, options = list(dom = "t")))
  num <- names(df)[vapply(df, is.numeric, logical(1))]
  dt <- DT::datatable(df, rownames = FALSE, extensions = "Buttons", class = "table table-sm table-hover compact",
                      options = list(pageLength = page, scrollX = TRUE, dom = "Bfrtip", buttons = c("copy", "csv", "excel"), ...))
  int_like <- num[vapply(df[num], function(z) all(is.na(z) | z == round(z)), logical(1))]
  if (length(setdiff(num, int_like))) dt <- DT::formatSignif(dt, setdiff(num, int_like), digits)
  dt
}
viridis_like <- function(name = "viridis", n = 9) {
  switch(name,
    viridis = grDevices::hcl.colors(n, "viridis"), magma = grDevices::hcl.colors(n, "magma"),
    plasma = grDevices::hcl.colors(n, "plasma"), inferno = grDevices::hcl.colors(n, "inferno"),
    RdYlGn = grDevices::hcl.colors(n, "RdYlGn"), Spectral = grDevices::hcl.colors(n, "Spectral"),
    Blues = rev(grDevices::hcl.colors(n, "Blues 3")), grDevices::hcl.colors(n, "viridis"))
}
# All file reading goes through read_any() (03a_import.R): content-based format
# detection, encoding / delimiter / decimal sniffing, header-row detection and
# clean conversion. Reader warnings never reach the console.
safe_read <- function(path, name, opts = list()) read_any(path, name, opts)$data

# Demo data: a realistic synthetic North-Sea-like dataset (reference 1995-2004,
# test 2005-2024 with warming and nutrient enrichment) so every module can be
# explored without uploads.
make_demo_data <- function(seed = 42) {
  set.seed(seed)
  st <- data.frame(Station = paste0("ST", sprintf("%02d", 1:10)),
                   latitude = c(54.18, 54.05, 53.90, 54.40, 54.60, 53.75, 54.85, 54.25, 53.60, 55.05),
                   longitude = c(7.90, 8.20, 7.50, 7.20, 8.10, 6.90, 8.30, 6.60, 7.05, 7.70))
  gen <- function(years, warming = 0, nutrient = 0, spatial = 0) {
    g <- expand.grid(s = seq_len(nrow(st)), m = 1:12, y = years); g <- g[stats::runif(nrow(g)) > 0.12, ]
    n <- nrow(g); season <- sin((g$m - 3) / 12 * 2 * base::pi)
    coast <- (st$longitude[g$s] - 6.5) / 2       # stations nearer the coast are more enriched
    nut <- nutrient * (1 + spatial * coast) * pmin(1, (g$y - min(years) + 1) / 8)
    temp <- 10 + 6 * season + warming * (g$y - 1995) / 10 + stats::rnorm(n, 0, 0.8)
    din <- exp(log(15) - 0.6 * season + nut + stats::rnorm(n, 0, 0.3))
    dip <- exp(log(0.8) - 0.5 * season + 0.7 * nut + stats::rnorm(n, 0, 0.3))
    chl <- exp(log(3) + 0.4 * season + 0.8 * nut + stats::rnorm(n, 0, 0.4))
    data.frame(
      Station = st$Station[g$s], latitude = st$latitude[g$s], longitude = st$longitude[g$s],
      Date = as.Date(sprintf("%d-%02d-%02d", g$y, g$m, sample(5:25, n, TRUE))), Year = g$y, Month = g$m,
      Diatoms = round(exp(log(2e4) + 0.8 * season + 0.6 * nut - 0.04 * (temp - 10) + stats::rnorm(n, 0, 0.5))),
      Dinoflagellates = round(exp(log(5e3) + 0.6 * season + 0.10 * (temp - 10) + 1.1 * nut + stats::rnorm(n, 0, 0.6))),
      Calanus = round(exp(log(300) + 0.5 * season - 0.09 * (temp - 10) - 0.4 * nut + stats::rnorm(n, 0, 0.5))),
      Acartia = round(exp(log(900) + 0.4 * season + 0.05 * (temp - 10) + stats::rnorm(n, 0, 0.5))),
      Temora = round(exp(log(500) + 0.4 * season + stats::rnorm(n, 0, 0.5))),
      Pseudocalanus = round(exp(log(700) + 0.3 * season - 0.05 * (temp - 10) + stats::rnorm(n, 0, 0.5))),
      Oithona = round(exp(log(1200) + 0.2 * season + 0.3 * nut + stats::rnorm(n, 0, 0.5))),
      Temperature = round(temp, 2), Salinity = round(32 - 0.4 * coast + stats::rnorm(n, 0, 0.5), 2),
      DIN = round(din, 2), DIP = round(dip, 3), Chlorophyll = round(chl, 2),
      Oxygen = round(9 - 0.25 * (temp - 10) - 0.4 * nut + stats::rnorm(n, 0, 0.4), 2),
      Secchi = round(pmax(4 - 0.25 * chl + stats::rnorm(n, 0, 0.4), 0.3), 2))
  }
  ref <- gen(1995:2004); test <- gen(2005:2024, warming = 1.5, nutrient = 0.9, spatial = 1)
  test$Diatoms[c(10, 50)] <- test$Diatoms[c(10, 50)] * 60; ref$Temperature[5] <- 45
  list(ref = ref, test = test)
}

#############################################################################
#  SERVER - CORE
#############################################################################
server_core <- function(input, output, session, rv, S) {

  # ---------------------------------------------------------- navigation
  observeEvent(input$main_nav, {
    if (identical(input$main_nav, "home")) toggle_sidebar("ctrl_sidebar", open = FALSE)
    else toggle_sidebar("ctrl_sidebar", open = TRUE)
  }, ignoreInit = FALSE)
  observeEvent(input$enter_platform, nav_select("main_nav", "data_overview"))

  # ---------------------------------------------------------- loading
  store_dataset <- function(which, d, name) {
    if (which == "ref") { rv$ref_raw <- d; rv$ref <- d; rv$ref_name <- name }
    else { rv$test_raw <- d; rv$test <- d; rv$test_name <- name }
    rv$res <- NULL; rv$eqr <- NULL; rv$ml <- NULL
    rv$ql_log <- c(rv$ql_log, sprintf("%s: %s dataset loaded (%s, %d rows x %d columns)",
                                      format(Sys.time(), "%H:%M:%S"), if (which == "ref") "Reference" else "Test", name, nrow(d), ncol(d) - 1))
  }
  drop_dataset <- function(which) {
    if (which == "ref") { rv$ref_raw <- NULL; rv$ref <- NULL; rv$ref_name <- NULL; rv$imp_ref <- NULL }
    else { rv$test_raw <- NULL; rv$test <- NULL; rv$test_name <- NULL; rv$imp_test <- NULL }
    rv[[paste0("demo_", which)]] <- FALSE
  }
  S$drop_dataset <- drop_dataset

  # Import a user file. Any synthetic demo dataset still loaded is removed so that
  # user data are never analysed together with demo data.
  import_file <- function(which, path, name, opts = list(), quiet = FALSE) {
    lab <- if (which == "ref") "Reference" else "Test"
    res <- tryCatch(read_any(path, name, opts), error = function(e) e)
    if (inherits(res, "error")) {
      rv[[paste0("imp_", which)]] <- list(path = path, name = name, opts = opts, error = conditionMessage(res))
      showNotification(sprintf("%s data could not be imported: %s", lab, conditionMessage(res)), type = "error", duration = 12)
      return(invisible(FALSE))
    }
    d <- res$data
    if (length(numeric_vars(d)) < 1) {
      showNotification(sprintf("%s data: no numeric indicator columns found. Check delimiter / decimal settings under Data > Import & Mapping.", lab), type = "warning", duration = 12)
    }
    other <- if (which == "ref") "test" else "ref"
    if (isTRUE(rv[[paste0("demo_", other)]])) {
      drop_dataset(other)
      showNotification(sprintf("Demo %s data removed so your data are not mixed with synthetic data. Please import your %s dataset.",
                               if (other == "ref") "Reference" else "Test", if (other == "ref") "Reference" else "Test"), type = "warning", duration = 10)
    }
    rv[[paste0("demo_", which)]] <- FALSE
    store_dataset(which, d, name)
    rv[[paste0("imp_", which)]] <- list(path = path, name = name, opts = opts, info = res$info, log = res$log)
    rv$ql_log <- c(rv$ql_log, paste0(format(Sys.time(), "%H:%M:%S"), " [", lab, " import] ", res$log))
    if (!quiet) showNotification(sprintf("%s data imported: %d rows, %d numeric variables (%s%s). Details: Data > Import & Mapping.", lab, nrow(d),
                                         length(numeric_vars(d)), toupper(res$info$format), if (!is.null(res$info$delimiter)) paste(",", res$info$delimiter) else ""),
                                 type = "message", duration = 7)
    sl <- suggest_long_layout(d)
    if (isTRUE(sl$likely_long) && !identical(opts$layout, "long"))
      showNotification(sprintf("%s data look like LONG format (one row per taxon: '%s' / '%s'). Convert them under Data > Import & Mapping.", lab, sl$taxon, sl$value),
                       type = "warning", duration = 12)
    invisible(TRUE)
  }
  S$import_file <- import_file
  safe_import <- function(w, f) tryCatch(import_file(w, f$datapath, f$name),
                                         error = function(e) showNotification(paste("Import failed:", conditionMessage(e)), type = "error", duration = 12))
  observeEvent(input$ref_data, safe_import("ref", input$ref_data))
  observeEvent(input$test_data, safe_import("test", input$test_data))

  load_demo <- function() {
    dd <- make_demo_data()
    for (w in c("ref", "test")) {
      d <- ensure_temporal_columns(dd[[w]]); d$.row_id <- seq_len(nrow(d)); store_dataset(w, d, "demo")
      rv[[paste0("demo_", w)]] <- TRUE; rv[[paste0("imp_", w)]] <- NULL
    }
    showNotification("Demo datasets loaded (synthetic): Reference 1995-2004, Test 2005-2024, 10 stations. They are removed automatically when you import your own data.",
                     type = "message", duration = 8)
  }
  observeEvent(input$load_demo, { load_demo(); shinyjs::reset("ref_data"); shinyjs::reset("test_data") })
  observeEvent(input$load_demo_home, { load_demo(); nav_select("main_nav", "data_overview") })

  output$data_status <- renderUI({
    pill <- function(ok, txt) span(class = paste("status-pill", if (ok) "status-ok" else "status-no"), if (ok) icon("check") else icon("xmark"), txt)
    demo <- isTRUE(rv$demo_ref) || isTRUE(rv$demo_test)
    tagList(if (demo) span(class = "status-pill status-demo", icon("flask"), "DEMO DATA (synthetic)"),
            pill(!is.null(rv$ref), if (is.null(rv$ref)) "Reference" else sprintf("Reference: %d rows", nrow(rv$ref))),
            pill(!is.null(rv$test), if (is.null(rv$test)) "Test" else sprintf("Test: %d rows", nrow(rv$test))),
            if (!is.null(rv$ref) && !identical(nrow(rv$ref), nrow(rv$ref_raw))) span(class = "status-pill", "Reference treated"),
            if (!is.null(rv$test) && !identical(nrow(rv$test), nrow(rv$test_raw))) span(class = "status-pill", "Test treated"))
  })

  # ---------------------------------------------------------- import & mapping page
  imp_cur <- reactive(rv[[paste0("imp_", input$imp_target %||% "ref")]])
  imp_data <- reactive(if ((input$imp_target %||% "ref") == "ref") rv$ref_raw else rv$test_raw)
  observeEvent(list(imp_cur(), input$imp_target), {
    ic <- imp_cur(); d <- imp_data()
    sh <- ic$info$sheets
    updateSelectInput(session, "imp_sheet", choices = if (length(sh)) c("Auto (largest sheet)" = "", sh) else c("(not a spreadsheet)" = ""),
                      selected = ic$opts$sheet %||% "")
    if (!is.null(d)) {
      cols <- setdiff(names(d), ".row_id"); roles <- detect_roles(d)
      for (r in names(ROLE_PATTERNS)) updateSelectInput(session, paste0("role_", r), choices = c("(none)" = "", cols), selected = roles[[r]])
      chr <- cols[!vapply(d[cols], is.numeric, logical(1))]; num <- numeric_vars(d); sl <- suggest_long_layout(d)
      updateSelectInput(session, "imp_taxon", choices = c("(choose)" = "", chr), selected = sl$taxon %||% "")
      updateSelectInput(session, "imp_value", choices = c("(choose)" = "", num), selected = sl$value %||% "")
    }
  }, ignoreNULL = FALSE)
  observeEvent(input$imp_reimport, {
    w <- input$imp_target %||% "ref"; ic <- imp_cur()
    if (is.null(ic$path)) { showNotification("Upload a file for this dataset first (sidebar). Demo data cannot be re-imported.", type = "warning"); return() }
    opts <- list(sheet = if (nzchar(input$imp_sheet %||% "")) input$imp_sheet else NULL, header_row = input$imp_header %||% 0,
                 delimiter = input$imp_delim %||% "auto", decimal = input$imp_decimal %||% "auto", encoding = input$imp_encoding %||% "auto",
                 dl = input$imp_dl %||% "half", layout = input$imp_layout %||% "wide",
                 taxon_col = if (identical(input$imp_layout, "long")) input$imp_taxon else NULL,
                 value_col = if (identical(input$imp_layout, "long")) input$imp_value else NULL)
    if (identical(opts$layout, "long") && (!nzchar(opts$taxon_col %||% "") || !nzchar(opts$value_col %||% ""))) {
      showNotification("For long format choose the taxon column and the value column.", type = "warning"); return()
    }
    tryCatch(import_file(w, ic$path, ic$name, opts), error = function(e) showNotification(paste("Re-import failed:", conditionMessage(e)), type = "error", duration = 10))
  })
  observeEvent(input$imp_apply_roles, {
    w <- input$imp_target %||% "ref"; d0 <- imp_data(); if (is.null(d0)) return()
    roles <- stats::setNames(lapply(names(ROLE_PATTERNS), function(r) input[[paste0("role_", r)]] %||% ""), names(ROLE_PATTERNS))
    chosen <- unlist(roles); chosen <- chosen[nzchar(chosen)]
    if (any(duplicated(chosen))) { showNotification("Each column can only have one role.", type = "error"); return() }
    fix <- function(d) { a <- apply_roles(d, roles); x <- ensure_temporal_columns(a$data); list(d = x, log = a$log) }
    out <- tryCatch(list(raw = fix(d0), work = fix(if (w == "ref") rv$ref else rv$test)), error = function(e) e)
    if (inherits(out, "error")) { showNotification(paste("Column roles could not be applied:", conditionMessage(out)), type = "error", duration = 10); return() }
    raw <- out$raw; work <- out$work
    if (w == "ref") { rv$ref_raw <- raw$d; rv$ref <- work$d } else { rv$test_raw <- raw$d; rv$test <- work$d }
    rv$res <- NULL; rv$eqr <- NULL
    rv$ql_log <- c(rv$ql_log, paste0(format(Sys.time(), "%H:%M:%S"), " [", w, " mapping] ", if (length(raw$log)) raw$log else "column roles confirmed"))
    showNotification("Column roles applied.", type = "message")
  })
  output$imp_report <- renderUI({
    ic <- imp_cur(); d <- imp_data(); w <- input$imp_target %||% "ref"
    if (isTRUE(rv[[paste0("demo_", w)]])) return(explain_box("This dataset is the built-in <b>synthetic demo</b>. Import your own file in the sidebar - the demo data are then removed automatically.", title = "Demo data"))
    if (is.null(ic) && is.null(d)) return(explain_box("No file imported yet. Use the sidebar to upload CSV, TXT/TSV, Excel (.xlsx / .xls), OpenDocument, JSON, RDS or zipped / gzipped text files.", title = "Import report"))
    if (!is.null(ic$error)) return(div(class = "explain", style = "border-left-color:#ff4d6d;", tags$b("Import failed: "), ic$error))
    i <- ic$info; roles <- if (!is.null(d)) detect_roles(d) else list()
    found <- names(roles)[nzchar(unlist(roles))]
    tagList(
      div(class = "kpi-row",
          kpi("Format", toupper(sub("_single", "", i$format)), paste0(htmltools::htmlEscape(i$file), if (!is.null(i$sheet)) paste0(" | sheet '", htmltools::htmlEscape(i$sheet), "'") else "")),
          kpi("Rows x columns", sprintf("%s x %d", format(nrow(d), big.mark = ","), ncol(d) - 1), sprintf("%d numeric indicator variables", length(numeric_vars(d)))),
          kpi("Encoding", switch(i$encoding %||% "binary", "windows-1252 / latin1" = "Latin-1", "UTF-8 (BOM)" = "UTF-8", "UTF-16LE" = "UTF-16", "UTF-16BE" = "UTF-16", i$encoding %||% "Binary"),
              sprintf("delimiter: %s | header row %s", i$delimiter %||% "-", i$header_row %||% 1)),
          kpi("Context columns", length(found), if (length(found)) paste(found, collapse = ", ") else "none detected - map them below", if (length(found) >= 3) "#2ee6a6" else "#ffb703")),
      div(class = "import-log", tags$ul(lapply(ic$log %||% "No changes were needed.", function(x) tags$li(x)))))
  })
  output$imp_preview <- renderDT({
    d <- imp_data(); req(d); dt_table(utils::head(d[, setdiff(names(d), ".row_id"), drop = FALSE], 200), page = 8)
  })
  output$imp_long_hint <- renderUI({
    d <- imp_data(); req(d); sl <- suggest_long_layout(d)
    if (!isTRUE(sl$likely_long)) return(NULL)
    div(class = "mode-banner mode-bi", icon("table-columns"),
        sprintf(" These data look like long format: one row per sample and taxon (taxon column '%s', value column '%s'). Choose 'Long' layout and re-import to get one column per taxon.", sl$taxon, sl$value))
  })

  # ---------------------------------------------------------- parameters
  common_numeric <- reactive({
    req(rv$ref)
    v <- numeric_vars(rv$ref)
    if (!is.null(rv$test)) v <- intersect(v, numeric_vars(rv$test))
    v
  })
  S$common_numeric <- common_numeric

  observeEvent(list(rv$ref, rv$test), {
    v <- tryCatch(common_numeric(), error = function(e) character(0)); if (!length(v)) return()
    taxa <- guess_taxa_vars(v); envv <- guess_env_vars(v)
    pick <- if (length(taxa) >= 2) taxa else v
    keep_or <- function(cur, choices, default) if (!is.null(cur) && cur %in% choices) cur else default
    p1 <- keep_or(isolate(input$param1), v, pick[1]); p2 <- keep_or(isolate(input$param2), v, setdiff(pick, p1)[1])
    updateSelectInput(session, "param1", choices = v, selected = p1)
    updateSelectInput(session, "param2", choices = v, selected = p2)
    p3cur <- isolate(input$param3)
    updateSelectInput(session, "param3", choices = c("(none)" = "", setdiff(v, c(p1, p2))),
                      selected = if (!is.null(p3cur) && p3cur %in% v) p3cur else "")
  }, ignoreNULL = FALSE)

  # keep Parameter 3 distinct from Parameters 1 and 2
  observeEvent(list(input$param1, input$param2), {
    v <- tryCatch(common_numeric(), error = function(e) character(0)); if (!length(v)) return()
    cur <- input$param3; ch <- setdiff(v, c(input$param1, input$param2))
    updateSelectInput(session, "param3", choices = c("(none)" = "", ch), selected = if (!is.null(cur) && cur %in% ch) cur else "")
  }, ignoreInit = TRUE)

  # ---------------------------------------------------------- reference period
  observeEvent(rv$ref_raw, {
    yr <- extract_year_range(rv$ref_raw); if (is.null(yr)) return()
    updateSliderInput(session, "ref_period_range", min = yr[1], max = yr[2], value = yr)
    updateNumericInput(session, "ref_start_typed", value = yr[1]); updateNumericInput(session, "ref_end_typed", value = yr[2])
    ys <- sort(unique(stats::na.omit(suppressWarnings(as.numeric(rv$ref_raw$Year)))))
    updateSelectizeInput(session, "ref_years_pick", choices = ys, selected = ys, server = TRUE)
    dcol <- find_context_column(rv$ref_raw, "date")
    if (!is.null(dcol)) {
      d <- safe_as_date(rv$ref_raw[[dcol]])
      if (any(!is.na(d))) updateDateRangeInput(session, "ref_dates", start = min(d, na.rm = TRUE), end = max(d, na.rm = TRUE),
                                               min = min(d, na.rm = TRUE), max = max(d, na.rm = TRUE))
    }
  })

  ref_period_args <- reactive({
    m <- input$ref_mode %||% "slider"
    if (m == "slider") list(mode = "range", from = input$ref_period_range[1], to = input$ref_period_range[2])
    else if (m == "typed") list(mode = "range", from = input$ref_start_typed, to = input$ref_end_typed)
    else if (m == "years") list(mode = "years", years = input$ref_years_pick)
    else list(mode = "dates", dates = input$ref_dates)
  })
  ref_period_data <- reactive({
    req(rv$ref); a <- ref_period_args()
    filter_reference_period(rv$ref, a$mode, a$from, a$to, a$years, a$dates)
  })
  S$ref_period_data <- ref_period_data
  S$ref_period_label <- reactive({
    a <- ref_period_args(); describe_reference_period(a$mode, a$from, a$to, a$years, a$dates)
  })
  output$ref_period_info <- renderUI({
    if (is.null(rv$ref)) return(span(class = "status-pill", "Load reference data first"))
    n <- nrow(ref_period_data()); yrs <- if ("Year" %in% names(ref_period_data())) length(unique(ref_period_data()$Year)) else NA
    span(class = paste("status-pill", if (n >= 10) "status-ok" else "status-no"),
         sprintf("%d reference samples%s", n, if (is.finite(yrs)) sprintf(" in %d years", yrs) else ""))
  })

  # ---------------------------------------------------------- pipeline
  run_pipeline <- function() {
    errs <- character(0)
    if (is.null(rv$ref)) errs <- c(errs, "load Reference data")
    if (is.null(rv$test)) errs <- c(errs, "load Test data")
    if (!isTruthy(input$param1) || !isTruthy(input$param2)) errs <- c(errs, "choose Parameters 1 and 2")
    else if (identical(input$param1, input$param2)) errs <- c(errs, "Parameters 1 and 2 must differ")
    if (length(errs)) { showNotification(paste("Cannot run yet:", paste(errs, collapse = "; ")), type = "warning", duration = 8); return(invisible(FALSE)) }
    ref_sel <- ref_period_data()
    if (nrow(ref_sel) < 5) { showNotification("Fewer than 5 reference samples in the selected reference period.", type = "error"); return(invisible(FALSE)) }
    ok <- tryCatch({
      withProgress(message = "Running PI-EI analysis", value = 0, {
        incProgress(0.15, detail = "Processing data")
        p3 <- if (isTruthy(input$param3)) input$param3 else ""
        yrs <- if ("Year" %in% names(ref_sel)) range(ref_sel$Year, na.rm = TRUE) else c(-Inf, Inf)
        pd <- process_data(ref_sel, rv$test, yrs[1], yrs[2],
                           list(param1 = input$param1, param2 = input$param2, param3 = p3), input$bg_conc %||% 0.001)
        if (is.null(pd$test) || !nrow(pd$test)) stop("No valid (positive, finite) Test observations for the chosen parameters.")
        incProgress(0.25, detail = "Building reference envelope")
        p <- input$envelope_p %||% 0.9
        env <- findEvn(pd$reference$y1, pd$reference$y2, p = p, expansion = input$env_expansion %||% "clip")
        incProgress(0.25, detail = "Computing PI")
        pir <- PIcalc(pd$test, env, p)
        pts <- pir$point_results
        pts$.row_id <- pd$test$.row_id
        pts <- fill_station(pts)
        pts$Season <- season_of(pts$Month)
        pts$inside_p12 <- pts$inside
        p3res <- NULL
        if (nzchar(p3) && "y3" %in% names(pd$reference) && "y3" %in% names(pd$test)) {
          e13 <- envelope_pi(pd$reference$y1, pd$reference$y3, pd$test$y1, pd$test$y3, p, input$env_expansion %||% "clip")
          e23 <- envelope_pi(pd$reference$y2, pd$reference$y3, pd$test$y2, pd$test$y3, p, input$env_expansion %||% "clip")
          if (!is.null(e13) && !is.null(e23)) {
            pts$inside_p13 <- e13$inside; pts$inside_p23 <- e23$inside
            votes <- pts$inside_p12 + pts$inside_p13 + pts$inside_p23
            rule <- input$p3_rule %||% "all"
            if (rule == "all") pts$inside <- votes == 3
            if (rule == "majority") pts$inside <- votes >= 2
            p3res <- list(e13 = e13$envelope, e23 = e23$envelope, rule = rule, name = p3,
                          PI = c(P1P2 = mean(pts$inside_p12[pts$valid]), P1P3 = e13$PI, P2P3 = e23$PI,
                                 Combined = mean(pts$inside[pts$valid])))
          }
        }
        k <- sum(pts$inside[pts$valid]); n <- sum(pts$valid)
        ci <- wilson_ci(k, n)
        bt <- tryCatch(stats::binom.test(k, n, p)$p.value, error = function(e) NA_real_)
        rv$res <- list(processed = pd, envelope = env, pi = pir, points = pts, p3 = p3res,
                       PI = k / n, n = n, k = k, ci = c(ci$lower, ci$upper), binom_p = bt, p = p,
                       param1 = input$param1, param2 = input$param2, param3 = p3,
                       expansion = input$env_expansion %||% "clip", bg = input$bg_conc,
                       ref_label = S$ref_period_label(), n_ref = nrow(pd$reference),
                       time = Sys.time())
        incProgress(0.25, detail = "Computing EQR")
        S$compute_eqr(silent = TRUE)
      })
      TRUE
    }, error = function(e) { showNotification(paste("Analysis failed:", conditionMessage(e)), type = "error", duration = 10); FALSE })
    if (isTRUE(ok)) {
      showNotification(sprintf("Analysis complete: PI = %.3f (%d of %d observations inside the envelope).", rv$res$PI, rv$res$k, rv$res$n),
                       type = "message", duration = 6)
      if (isTRUE(input$main_nav %in% c("home", "data_import", "data_overview", "data_quality"))) nav_select("main_nav", "piei")
    }
    invisible(ok)
  }
  S$run_pipeline <- run_pipeline
  observeEvent(input$run_analysis, run_pipeline())

  output$run_status <- renderUI({
    if (is.null(rv$res)) return(div(style = "margin-top:.5rem; font-size:.8rem; color:#8fb3d1;", "Not run yet"))
    div(style = "margin-top:.5rem; font-size:.8rem;",
        span(class = "status-pill status-ok", icon("check"), sprintf("PI %.3f", rv$res$PI)),
        if (!is.null(rv$eqr$assess)) span(class = "status-pill status-ok", sprintf("EQR %.3f (%s)", rv$eqr$assess$eqr, if (rv$eqr$mode == "standard") "std" else "bi-dir")),
        div(style = "color:#8fb3d1; margin-top:.2rem;", format(rv$res$time, "%H:%M:%S"), " | ref. ", rv$res$ref_label))
  })

  # ---------------------------------------------------------- shared reactives
  S$points <- reactive({ req(rv$res); rv$res$points })
  S$station_pi <- reactive({
    d <- pi_by_group(S$points(), "Station"); if (is.null(d)) return(NULL)
    d$Status <- pi_status(d$PI); d
  })
  S$annual_pi <- reactive(pi_by_group(S$points(), "Year"))
  S$station_year_pi <- reactive(pi_by_group(S$points(), c("Station", "Year")))

  S$stations <- reactive({
    sp <- tryCatch(S$station_pi(), error = function(e) NULL)
    se <- rv$eqr$station
    if (is.null(sp) && is.null(se)) return(NULL)
    if (is.null(sp)) {
      out <- se[, c("Station", "n", "EQR", "EQR_lower", "EQR_upper", "Class", "Confidence", "latitude", "longitude")]
      out$PI <- NA_real_; out$PI_lower <- NA_real_; out$PI_upper <- NA_real_; out$Status <- NA_character_
    } else {
      out <- sp[, c("Station", "n", "PI", "PI_lower", "PI_upper", "Status", "latitude", "longitude")]
      if (!is.null(se)) {
        out <- merge(out, se[, c("Station", "EQR", "EQR_lower", "EQR_upper", "Class", "Confidence")], by = "Station", all = TRUE)
      } else { out$EQR <- NA_real_; out$EQR_lower <- NA_real_; out$EQR_upper <- NA_real_; out$Class <- NA_character_; out$Confidence <- NA_real_ }
    }
    rank_pi <- match(out$Status, c("Degraded", "Poor", "Moderate", "Good", "Excellent", "Pristine"))
    rank_pi <- pmin(pmax(rank_pi - 1, 1), 5)
    rank_eqr <- match(out$Class, c("Bad", "Poor", "Moderate", "Good", "High"))
    out$agreement <- 1 - abs(rank_pi - rank_eqr) / 4
    out
  })
}

#############################################################################
#  SERVER - DATA OVERVIEW, QUALITY & OUTLIERS, ADVANCED ANALYTICS
#############################################################################
server_data <- function(input, output, session, rv, S) {

  get_ds <- function(w) switch(w, ref = rv$ref, test = rv$test, ref_raw = rv$ref_raw, test_raw = rv$test_raw)
  vars_of <- function(d) if (is.null(d)) character(0) else numeric_vars(d)

  # ---------------------------------------------------------- KPIs
  output$data_kpis <- renderUI({
    if (is.null(rv$ref) && is.null(rv$test))
      return(explain_box("Upload a Reference and a Test dataset in the sidebar (or click <b>Load demo datasets</b>). ",
                         "Each file needs numeric indicator columns; optional context columns are detected automatically: ",
                         "<b>Station</b>, <b>Date</b> / <b>Year</b> / <b>Month</b>, <b>latitude</b> / <b>longitude</b>.", title = "Getting started"))
    one <- function(d, lab) {
      if (is.null(d)) return(kpi(lab, "-", "not loaded"))
      yr <- extract_year_range(d); st <- find_context_column(d, "station")
      compl <- round(100 * mean(stats::complete.cases(d[, vars_of(d), drop = FALSE])), 1)
      kpi(lab, format(nrow(d), big.mark = ","),
          sprintf("%d variables | %s | %s stations | %s%% complete rows", length(vars_of(d)),
                  if (is.null(yr)) "no dates" else paste(yr, collapse = "-"),
                  if (is.null(st)) "no" else length(unique(d[[st]])), compl))
    }
    div(class = "kpi-row", one(rv$ref, "Reference samples"), one(rv$test, "Test samples"),
        kpi("Shared variables", length(intersect(vars_of(rv$ref), vars_of(rv$test))), "usable for PI / analytics"),
        kpi("Environmental variables", length(guess_env_vars(intersect(vars_of(rv$ref), vars_of(rv$test)))), "auto-detected by name"))
  })

  summary_data <- reactive({
    d <- get_ds(input$summary_dataset %||% "ref"); req(d)
    robust_summary(d, vars_of(d), input$summary_outlier_method %||% "iqr")
  })
  output$robust_summary_tbl <- renderDT(dt_table(summary_data(), page = 15))
  output$robust_summary_tbl_explain <- renderUI({
    s <- summary_data(); req(nrow(s))
    skewed <- s$Variable[is.finite(s$Skewness) & abs(s$Skewness) > 2]
    hi_out <- s$Variable[s$`Outliers %` > 5]
    miss <- s$Variable[s$`Missing %` > 10]
    explain_box(sprintf("<b>%d variables</b> summarised. Robust statistics (median, MAD, IQR) are shown next to mean and SD because plankton data are typically right-skewed and contain extreme blooms. ", nrow(s)),
      if (length(skewed)) sprintf("Strongly skewed (|skewness| > 2): <b>%s</b> - a log transformation (as used by the PI) is appropriate. ", paste(utils::head(skewed, 8), collapse = ", ")) else "No variable is strongly skewed. ",
      if (length(hi_out)) sprintf("More than 5%% of values are flagged in <b>%s</b>; inspect them under <i>Quality &amp; Outliers</i> before deciding on treatment. ", paste(utils::head(hi_out, 8), collapse = ", ")) else "Outlier rates are low for all variables. ",
      if (length(miss)) sprintf("More than 10%% missing: <b>%s</b>.", paste(miss, collapse = ", ")) else "")
  })

  # ---------------------------------------------------------- coverage
  output$coverage_heatmap <- renderPlotly({
    if (is.null(rv$ref) && is.null(rv$test)) return(empty_plot("Load data to see sampling coverage."))
    mk <- function(d, lab) if (!is.null(d) && all(c("Year", "Month") %in% names(d))) data.frame(Dataset = lab, Year = d$Year, Month = d$Month) else NULL
    d <- rbind(mk(rv$ref, "Reference"), mk(rv$test, "Test")); if (is.null(d) || !nrow(d)) return(empty_plot("No Year / Month information found."))
    agg <- d %>% dplyr::count(Dataset, Year, Month)
    plot_ly(agg, x = ~Year, y = ~Month, z = ~n, type = "heatmap", colorscale = list(c(0, "#0b2236"), c(0.3, "#0f6c8c"), c(0.65, "#18a6b8"), c(1, "#d9fff4")),
            text = ~paste0(Dataset, " ", Year, "-", month.abb[Month], ": ", n, " samples"), hoverinfo = "text",
            colorbar = list(title = "Samples")) %>%
      pl_layout(xlab = "Year", ylab = "Month", yaxis = list(tickvals = 1:12, ticktext = month.abb, autorange = "reversed"))
  })
  output$coverage_heatmap_explain <- renderUI({
    req(rv$ref)
    yr_r <- extract_year_range(rv$ref); yr_t <- extract_year_range(rv$test)
    explain_box("Each cell counts the samples taken in a given month and year. Gaps (dark cells) mean that seasonal or inter-annual comparisons for those periods rest on few or no observations. ",
      if (!is.null(yr_r)) sprintf("Reference data span <b>%s</b>", paste(yr_r, collapse = "-")) else "",
      if (!is.null(yr_t)) sprintf("; Test data span <b>%s</b>.", paste(yr_t, collapse = "-")) else ".",
      " Uneven seasonal coverage between the two datasets can bias the PI, because plankton communities differ strongly between seasons.")
  })
  output$station_coverage <- renderPlotly({
    mk <- function(d, lab) { if (is.null(d)) return(NULL); st <- find_context_column(d, "station"); if (is.null(st) || !"Year" %in% names(d)) return(NULL)
      data.frame(Dataset = lab, Station = as.character(d[[st]]), Year = d$Year) }
    d <- rbind(mk(rv$ref, "Reference"), mk(rv$test, "Test")); if (is.null(d) || !nrow(d)) return(empty_plot("Needs a Station and a Year column."))
    agg <- d %>% dplyr::count(Station, Year)
    plot_ly(agg, x = ~Year, y = ~Station, z = ~n, type = "heatmap", colorscale = "Viridis",
            hovertemplate = "%{y} - %{x}: %{z} samples<extra></extra>", colorbar = list(title = "Samples")) %>%
      pl_layout(xlab = "Year", ylab = NULL)
  })
  output$station_coverage_explain <- renderUI({
    req(rv$test); st <- find_context_column(rv$test, "station"); if (is.null(st)) return(NULL)
    n <- table(rv$test[[st]])
    explain_box(sprintf("Test data come from <b>%d stations</b> (median %d samples per station, range %d-%d). ", length(n), as.integer(stats::median(n)), min(n), max(n)),
                "Stations with few samples will have wide confidence intervals in the station-level PI and EQR.")
  })
  output$missing_plot <- renderPlotly({
    mk <- function(d, lab) if (is.null(d)) NULL else { v <- vars_of(d); data.frame(Dataset = lab, Variable = v, Missing = vapply(v, function(x) 100 * mean(!is.finite(d[[x]])), numeric(1))) }
    d <- rbind(mk(rv$ref, "Reference"), mk(rv$test, "Test")); if (is.null(d)) return(empty_plot("Load data first."))
    plot_ly(d, x = ~Variable, y = ~Missing, color = ~Dataset, colors = c(COL_REF, COL_TEST), type = "bar",
            hovertemplate = "%{x}: %{y:.1f}% missing<extra></extra>") %>% pl_layout(ylab = "% missing", xlab = NULL)
  })
  output$missing_plot_explain <- renderUI({
    req(rv$ref); v <- vars_of(rv$ref); m <- vapply(v, function(x) mean(!is.finite(rv$ref[[x]])), numeric(1))
    explain_box(if (all(m == 0)) "No missing values in the Reference data. " else sprintf("Largest share missing in the Reference data: <b>%s</b> (%.1f%%). ", names(which.max(m)), 100 * max(m)),
                "Missing values are never imputed by the PI or EQR - affected rows are simply excluded for the variables concerned.")
  })

  # ---------------------------------------------------------- distributions
  observe({
    v <- union(vars_of(rv$ref), vars_of(rv$test)); if (!length(v)) return()
    updateSelectInput(session, "dist_var", choices = v, selected = keep_sel(isolate(input$dist_var), v))
  })
  output$dist_plot <- renderPlotly({
    req(input$dist_var)
    mk <- function(d, lab) if (!is.null(d) && input$dist_var %in% names(d)) data.frame(Dataset = lab, value = suppressWarnings(as.numeric(d[[input$dist_var]]))) else NULL
    d <- rbind(mk(rv$ref, "Reference"), mk(rv$test, "Test")); if (is.null(d)) return(empty_plot("Variable not found."))
    d <- d[is.finite(d$value), ]
    if (!nrow(d)) return(empty_plot("No values."))
    lg <- identical(input$dist_scale, "log") && all(d$value > 0)
    d$y <- if (lg) log10(d$value) else d$value
    d$txt <- sprintf("%s: %s", d$Dataset, signif(d$value, 4))
    p <- plot_ly()
    for (g in unique(d$Dataset)) {
      dg <- d[d$Dataset == g, ]; col <- if (g == "Reference") COL_REF else COL_TEST
      p <- p %>% add_trace(data = dg, x = ~Dataset, y = ~y, type = "violin", name = g, box = list(visible = TRUE), meanline = list(visible = TRUE),
                           points = "outliers", spanmode = "hard", line = list(color = col), fillcolor = grDevices::adjustcolor(col, 0.35),
                           marker = list(color = col, size = 4), text = ~txt, hoverinfo = "text")
    }
    ya <- if (lg) log_ticks(range(d$y)) else list()
    p %>% pl_layout(ylab = if (lg) paste(input$dist_var, "(log scale)") else input$dist_var, xlab = NULL, yaxis = ya, legend = list(orientation = "h", y = -0.1))
  })
  output$dist_plot_explain <- renderUI({
    req(input$dist_var, rv$ref, rv$test)
    r <- compare_groups(rv$ref, rv$test, input$dist_var); req(nrow(r))
    explain_box(sprintf("Median <b>%s</b> is %s in the Reference data and %s in the Test data (%+.1f%%). ", input$dist_var,
                        signif(r[[4]], 4), signif(r[[5]], 4), r$Change_pct),
                sprintf("Cliff's delta = %.2f (<b>%s</b> effect; Wilcoxon p %s). ", r$Cliffs_delta, tolower(r$Effect), fmt_p(r$Wilcoxon_p)),
                "Cliff's delta is the probability that a random Test value exceeds a random Reference value minus the reverse; it ranges from -1 to +1 and is robust to skewness.")
  })

  # ---------------------------------------------------------- preview
  output$preview_tbl <- renderDT({
    d <- get_ds(input$preview_dataset %||% "ref"); req(d)
    dt_table(d[, setdiff(names(d), ".row_id"), drop = FALSE], page = 12)
  })

  # ---------------------------------------------------------- outliers
  observe({
    d <- get_ds(input$ol_dataset %||% "ref"); v <- vars_of(d); if (!length(v)) return()
    cur <- isolate(input$ol_vars); sel <- if (length(intersect(cur, v))) intersect(cur, v) else utils::head(v, 6)
    updateSelectizeInput(session, "ol_vars", choices = v, selected = sel)
  })
  observeEvent(input$ol_method, {
    updateNumericInput(session, "ol_k", value = switch(input$ol_method, iqr = 1.5, log_iqr = 1.5, hampel = 3.5, zscore = 3, 3))
  })
  ol_flags <- reactive({
    d <- get_ds(input$ol_dataset %||% "ref"); req(d, length(input$ol_vars))
    outlier_table(d, input$ol_vars, input$ol_method, input$ol_k, input$ol_alpha %||% 0.975)
  })
  output$outlier_tbl <- renderDT(dt_table(ol_flags(), page = 12))
  output$outlier_plot <- renderPlotly({
    d <- get_ds(input$ol_dataset %||% "ref"); req(d, length(input$ol_vars))
    vars <- input$ol_vars
    long <- do.call(rbind, lapply(vars, function(v) {
      x <- suppressWarnings(as.numeric(d[[v]]))
      tx <- if (input$ol_method == "log_iqr") log10(pmax(x, 0) + 1) else x
      z <- (tx - stats::median(tx, na.rm = TRUE)) / (stats::mad(tx, na.rm = TRUE) + 1e-12)
      data.frame(Variable = v, z = z, value = x, row = seq_along(x))
    }))
    fl <- ol_flags()
    long$flag <- if (nrow(fl) && input$ol_method == "mahalanobis") long$row %in% fl$Row else
      paste(long$Variable, long$row) %in% paste(fl$Variable, fl$Row)
    long <- long[is.finite(long$z), ]
    p <- plot_ly() %>%
      add_trace(data = long, x = ~Variable, y = ~z, type = "box", boxpoints = FALSE, name = "Distribution",
                line = list(color = "#4cc9f0"), fillcolor = "rgba(76,201,240,0.15)")
    if (any(long$flag)) p <- p %>%
      add_trace(data = long[long$flag, ], x = ~Variable, y = ~z, type = "scatter", mode = "markers", name = "Flagged",
                marker = list(color = COL_OUT, size = 8, line = list(color = "#fff", width = 0.5)),
                text = ~paste0("Row ", row, "<br>", Variable, " = ", signif(value, 5)), hoverinfo = "text")
    p %>% pl_layout(ylab = "Robust z (median / MAD)", xlab = NULL)
  })
  output$outlier_plot_explain <- renderUI({
    fl <- ol_flags(); d <- get_ds(input$ol_dataset %||% "ref"); req(d)
    meth <- switch(input$ol_method, iqr = sprintf("Tukey fences (Q1 - %.1f x IQR, Q3 + %.1f x IQR)", input$ol_k, input$ol_k),
                   log_iqr = sprintf("Tukey fences on log10(x+1) with k = %.1f - recommended for abundances", input$ol_k),
                   hampel = sprintf("the Hampel identifier (|x - median| / MAD > %.1f)", input$ol_k),
                   zscore = sprintf("classical z-scores (|z| > %.1f) - sensitive to the outliers it is looking for", input$ol_k),
                   mahalanobis = sprintf("robust Mahalanobis distance on a Minimum Covariance Determinant estimate (chi-square %.3f quantile) - flags unusual combinations of values", input$ol_alpha %||% 0.975))
    explain_box(sprintf("Detection uses %s. <b>%d</b> value(s) in <b>%d</b> row(s) are flagged out of %d rows. ", meth, nrow(fl), length(unique(fl$Row)), nrow(d)),
                "Flagged values are not necessarily errors - plankton blooms are real extremes. Check them against field notes before treating; winsorising keeps the sample but limits its leverage.")
  })
  observeEvent(input$ol_apply, {
    w <- input$ol_dataset %||% "ref"; d <- get_ds(w); req(d, length(input$ol_vars))
    tr <- treat_outliers(d, input$ol_vars, input$ol_method, input$ol_k, input$ol_action, input$ol_alpha %||% 0.975)
    rv$ol_before <- d[[input$ol_vars[1]]]
    if (w == "ref") rv$ref <- tr$data else rv$test <- tr$data
    rv$ql_log <- c(rv$ql_log, paste0(format(Sys.time(), "%H:%M:%S"), " [", if (w == "ref") "Reference" else "Test", "] ", tr$log))
    rv$res <- NULL; rv$eqr <- NULL
    showNotification(sprintf("Treatment applied (%d change record(s)). Re-run the analysis to update results.", length(tr$log)), type = "message")
  })
  observeEvent(input$ol_revert, {
    w <- input$ol_dataset %||% "ref"
    if (w == "ref") rv$ref <- rv$ref_raw else rv$test <- rv$test_raw
    rv$ql_log <- c(rv$ql_log, paste0(format(Sys.time(), "%H:%M:%S"), " [", w, "] reverted to original upload"))
    rv$res <- NULL; rv$eqr <- NULL; rv$ol_before <- NULL
    showNotification("Reverted to the original upload.", type = "message")
  })
  output$ol_log <- renderUI({
    if (!length(rv$ql_log)) return(NULL)
    div(style = "margin-top:.7rem; max-height:180px; overflow:auto; font-family:'JetBrains Mono'; font-size:.78rem; color:#a9c6df;",
        HTML(paste(rev(rv$ql_log), collapse = "<br/>")))
  })
  observe({
    v <- input$ol_vars; if (!length(v)) return()
    updateSelectInput(session, "ol_ba_var", choices = v, selected = keep_sel(isolate(input$ol_ba_var), v))
  })
  ba_data <- reactive({
    w <- input$ol_dataset %||% "ref"; v <- keep_sel(input$ol_ba_var, input$ol_vars)
    req(v, get_ds(w), get_ds(paste0(w, "_raw")))
    orig <- suppressWarnings(as.numeric(get_ds(paste0(w, "_raw"))[[v]])); now <- suppressWarnings(as.numeric(get_ds(w)[[v]]))
    validate(need(length(orig) && length(now), "Variable not found in this dataset."))
    list(v = v, w = w, orig = orig[is.finite(orig)], now = now[is.finite(now)],
         changed = length(orig) == length(now) && any(xor(is.finite(orig), is.finite(now)) | (is.finite(orig) & is.finite(now) & orig != now)),
         n_orig_rows = nrow(get_ds(paste0(w, "_raw"))), n_now_rows = nrow(get_ds(w)))
  })
  output$ol_before_after <- renderPlotly({
    b <- ba_data(); if (!length(b$orig) && !length(b$now)) return(empty_plot("No finite values for this variable."))
    lg <- use_log(c(b$orig, b$now)); tf <- function(x) if (lg) log10(x) else x
    xo <- tf(b$orig); xn <- tf(b$now)
    br <- pretty(range(c(xo, xn)), n = 40); if (length(br) < 3) br <- seq(min(c(xo, xn)) - 0.5, max(c(xo, xn)) + 0.5, length.out = 10)
    ho <- graphics::hist(xo, breaks = br, plot = FALSE); hn <- graphics::hist(xn, breaks = br, plot = FALSE)
    mids <- ho$mids; wdt <- diff(br)[1]
    lab <- function(m) if (lg) signif(10^m, 3) else signif(m, 4)
    p <- plot_ly() %>%
      add_bars(x = mids, y = ho$counts, width = wdt, name = "Original upload", marker = list(color = "rgba(143,179,209,0.55)", line = list(color = "#8fb3d1", width = 0.5)),
               hovertext = sprintf("Original: %d values around %s", ho$counts, lab(mids)), hoverinfo = "text") %>%
      add_bars(x = mids, y = hn$counts, width = wdt * 0.55, name = "Working copy", marker = list(color = "rgba(46,230,166,0.85)"),
               hovertext = sprintf("Working copy: %d values around %s", hn$counts, lab(mids)), hoverinfo = "text") %>%
      layout(barmode = "overlay", bargap = 0)
    xa <- if (lg) c(log_ticks(range(br)), list(range = range(br))) else list(range = range(br))
    p %>% pl_layout(xlab = if (lg) paste(b$v, "(log scale)") else b$v, ylab = "Count", xaxis = xa)
  })
  output$ol_before_after_explain <- renderUI({
    b <- ba_data(); q <- function(x, f) if (length(x)) signif(f(x), 4) else NA
    status <- if (b$n_now_rows != b$n_orig_rows) sprintf("<b>%d rows were removed</b> from this dataset (%d -> %d). ", b$n_orig_rows - b$n_now_rows, b$n_orig_rows, b$n_now_rows)
              else if (b$changed) "<b>Values of this variable have been modified</b> by a treatment. "
              else "No treatment has changed this variable yet - the two distributions are identical. "
    explain_box(status,
      sprintf("Original: median %s, range %s - %s (n = %d). Working copy: median %s, range %s - %s (n = %d). ",
              q(b$orig, stats::median), q(b$orig, min), q(b$orig, max), length(b$orig), q(b$now, stats::median), q(b$now, min), q(b$now, max), length(b$now)),
      "Grey bars = original upload, green bars = working copy used by all analyses. Use <b>Revert</b> to restore the original at any time.")
  })

  # ---------------------------------------------------------- advanced analytics
  observe({
    v <- tryCatch(S$common_numeric(), error = function(e) character(0)); if (!length(v)) return()
    cur <- isolate(input$aa_vars)
    updateSelectizeInput(session, "aa_vars", choices = v, selected = if (length(intersect(cur, v)) >= 2) intersect(cur, v) else utils::head(v, 12))
    updateSelectInput(session, "aa_temporal_var", choices = v, selected = keep_sel(isolate(input$aa_temporal_var), v, if ("Temperature" %in% v) "Temperature" else v[1]))
  })
  aa_ready <- reactive({ req(rv$ref, rv$test, length(input$aa_vars) >= 2); TRUE })
  aa_ref <- reactive({ req(rv$ref); tryCatch(S$ref_period_data(), error = function(e) rv$ref) })

  shift_tab <- reactive({ aa_ready(); compare_groups(aa_ref(), rv$test, input$aa_vars) })
  output$aa_shift_tbl <- renderDT(dt_table(shift_tab(), page = 12))
  output$aa_shift_plot <- renderPlotly({
    s <- shift_tab(); if (!nrow(s)) return(empty_plot("Select at least two shared variables."))
    s <- s[order(s$Cliffs_delta), ]; s$Variable <- factor(s$Variable, levels = s$Variable)
    s$col <- ifelse(s$Wilcoxon_p_adj < 0.05, ifelse(s$Cliffs_delta > 0, COL_TEST, COL_REF), "#6c8299")
    plot_ly(s, y = ~Variable, x = ~Cliffs_delta, type = "bar", orientation = "h", marker = list(color = ~col),
            hovertext = ~paste0(Variable, "<br>delta = ", round(Cliffs_delta, 3), " (", Effect, ")<br>adj. p = ", signif(Wilcoxon_p_adj, 3)),
            hoverinfo = "text") %>%
      pl_layout(xlab = "Cliff's delta (Test vs Reference)", ylab = NULL, xaxis = list(range = c(-1, 1)),
                shapes = lapply(c(-0.474, -0.147, 0.147, 0.474), function(v) list(type = "line", x0 = v, x1 = v, y0 = 0, y1 = 1, yref = "paper",
                                                                               line = list(color = "rgba(255,255,255,.25)", dash = "dot"))))
  })
  output$aa_shift_plot_explain <- renderUI({
    s <- shift_tab(); req(nrow(s))
    up <- s$Variable[s$Wilcoxon_p_adj < 0.05 & s$Cliffs_delta > 0]; dn <- s$Variable[s$Wilcoxon_p_adj < 0.05 & s$Cliffs_delta < 0]
    big <- s$Variable[abs(s$Cliffs_delta) >= 0.474]
    explain_box(sprintf("Of %d variables, <b>%d increased</b> and <b>%d decreased</b> significantly in the Test data relative to the Reference period (Benjamini-Hochberg-adjusted Wilcoxon tests). ", nrow(s), length(up), length(dn)),
      if (length(up)) sprintf("Higher in Test: %s. ", paste(up, collapse = ", ")) else "",
      if (length(dn)) sprintf("Lower in Test: %s. ", paste(dn, collapse = ", ")) else "",
      if (length(big)) sprintf("Large effects (|delta| &ge; 0.474): <b>%s</b>. ", paste(big, collapse = ", ")) else "No variable shows a large effect. ",
      "Dotted lines mark the conventional small / medium / large thresholds.")
  })

  pca_res <- reactive({ aa_ready(); pca_ref_test(aa_ref(), rv$test, input$aa_vars, input$aa_transform) })
  output$aa_pca_plot <- renderPlotly({
    r <- pca_res(); if (is.null(r)) return(empty_plot("PCA needs at least two complete variables."))
    sc <- r$scores
    ell <- do.call(rbind, lapply(split(sc, sc$Group), function(g) {
      if (nrow(g) < 4) return(NULL)
      cv <- stats::cov(g[, c("PC1", "PC2")]); ctr <- colMeans(g[, c("PC1", "PC2")]); t <- seq(0, 2 * base::pi, length.out = 100)
      ev <- eigen(cv); pts <- cbind(cos(t), sin(t)) %*% diag(sqrt(ev$values * stats::qchisq(0.95, 2))) %*% t(ev$vectors)
      data.frame(Group = g$Group[1], x = pts[, 1] + ctr[1], y = pts[, 2] + ctr[2])
    }))
    ld <- r$loadings; sc_max <- max(abs(c(sc$PC1, sc$PC2))); ld_scale <- sc_max / max(abs(c(ld$PC1, ld$PC2))) * 0.8
    p <- plot_ly() %>%
      add_trace(data = sc, x = ~PC1, y = ~PC2, color = ~Group, colors = c(COL_REF, COL_TEST), type = "scatter", mode = "markers",
                marker = list(size = 6, opacity = 0.55), hovertemplate = "%{x:.2f}, %{y:.2f}<extra>%{fullData.name}</extra>")
    if (!is.null(ell)) for (g in unique(ell$Group)) p <- p %>% add_trace(data = ell[ell$Group == g, ], x = ~x, y = ~y, type = "scatter", mode = "lines",
                                                                       line = list(color = if (g == "Reference") COL_REF else COL_TEST, width = 2.5),
                                                                       name = paste(g, "95% ellipse"), hoverinfo = "skip")
    for (i in seq_len(nrow(ld))) {
      hx <- ld$PC1[i] * ld_scale; hy <- ld$PC2[i] * ld_scale
      p <- p %>% add_annotations(x = hx, y = hy, ax = 0, ay = 0, axref = "x", ayref = "y", text = "", showarrow = TRUE,
                                 arrowhead = 2, arrowsize = 1, arrowwidth = 1.6, arrowcolor = "#ffd166") %>%
        add_annotations(x = hx * 1.12, y = hy * 1.12, text = rownames(ld)[i], showarrow = FALSE,
                        font = list(color = "#ffd166", size = 11), bgcolor = "rgba(4,16,25,.65)")
    }
    p %>% pl_layout(xlab = sprintf("PC1 (%.1f%%)", 100 * r$var_exp[1]), ylab = sprintf("PC2 (%.1f%%)", 100 * r$var_exp[2]))
  })
  output$aa_pca_plot_explain <- renderUI({
    r <- pca_res(); req(r)
    top1 <- rownames(r$loadings)[order(-abs(r$loadings$PC1))][1:min(3, nrow(r$loadings))]
    top2 <- rownames(r$loadings)[order(-abs(r$loadings$PC2))][1:min(3, nrow(r$loadings))]
    explain_box(sprintf("The first two components explain <b>%.1f%%</b> of the variance (PC1 %.1f%%, PC2 %.1f%%). PC1 is driven mainly by <b>%s</b>; PC2 by <b>%s</b>. ",
                        100 * sum(r$var_exp[1:2]), 100 * r$var_exp[1], 100 * r$var_exp[2], paste(top1, collapse = ", "), paste(top2, collapse = ", ")),
      sprintf("The Reference and Test centroids are %.2f units apart in full PC space; a permutation test gives p = %s, so the multivariate state %s. ",
              r$centroid_dist, fmt_p(r$perm_p), if (r$perm_p < 0.05) "<b>differs significantly</b> between the two datasets" else "is <b>not significantly different</b>"),
      "Arrows (yellow) are variable loadings: samples lying in the direction of an arrow have high values of that variable.")
  })
  output$aa_pca_loadings <- renderPlotly({
    r <- pca_res(); if (is.null(r)) return(empty_plot())
    ld <- r$loadings; ld$Variable <- rownames(ld)
    long <- rbind(data.frame(Variable = ld$Variable, PC = "PC1", Loading = ld$PC1), data.frame(Variable = ld$Variable, PC = "PC2", Loading = ld$PC2))
    plot_ly(long, x = ~Loading, y = ~Variable, color = ~PC, colors = c("#ffd166", "#4cc9f0"), type = "bar", orientation = "h") %>%
      layout(barmode = "group") %>% pl_layout(xlab = "Loading", ylab = NULL)
  })

  pcoa_res <- reactive({
    aa_ready(); taxa <- guess_taxa_vars(input$aa_vars); if (length(taxa) < 2) taxa <- input$aa_vars
    pcoa_bray(aa_ref(), rv$test, taxa)
  })
  output$aa_pcoa_plot <- renderPlotly({
    r <- pcoa_res(); if (is.null(r)) return(empty_plot("Needs at least two non-negative abundance variables."))
    plot_ly(r$points, x = ~Axis1, y = ~Axis2, color = ~Group, colors = c(COL_REF, COL_TEST), type = "scatter", mode = "markers",
            marker = list(size = 7, opacity = 0.65, line = list(color = "rgba(255,255,255,.3)", width = 0.5))) %>%
      pl_layout(xlab = sprintf("PCoA 1 (%.1f%%)", 100 * r$var_exp[1]), ylab = sprintf("PCoA 2 (%.1f%%)", 100 * r$var_exp[2]))
  })
  output$aa_pcoa_plot_explain <- renderUI({
    r <- pcoa_res(); req(r)
    strength <- if (r$R > 0.75) "very strong" else if (r$R > 0.5) "strong" else if (r$R > 0.25) "moderate" else if (r$R > 0.1) "weak" else "negligible"
    explain_box(sprintf("Principal Coordinates Analysis of Bray-Curtis dissimilarities (n = %d samples, sub-sampled for speed). ", r$n),
      sprintf("ANOSIM R = <b>%.3f</b> (p = %s): the separation between Reference and Test community composition is <b>%s</b>. ", r$R, fmt_p(r$p), strength),
      "R near 0 means the two groups are as different internally as from each other; R near 1 means they form distinct clusters. ",
      "Bray-Curtis focuses on relative composition and ignores joint absences, which makes it the standard choice for plankton community data.")
  })

  clus_res <- reactive({ aa_ready(); cluster_analysis(aa_ref(), rv$test, input$aa_vars, k = input$aa_k, transform = input$aa_transform) })
  output$aa_cluster_plot <- renderPlotly({
    r <- clus_res(); if (is.null(r)) return(empty_plot("Not enough complete observations."))
    plot_ly(r$points, x = ~PC1, y = ~PC2, color = ~Cluster, colors = viridis_like("viridis", max(3, r$k)), symbol = ~Group,
            symbols = c("circle", "diamond"), type = "scatter", mode = "markers", marker = list(size = 7, opacity = 0.75)) %>%
      pl_layout(xlab = "PC1", ylab = "PC2")
  })
  output$aa_cluster_plot_explain <- renderUI({
    r <- clus_res(); req(r); comp <- r$composition
    share <- if ("Test" %in% names(comp)) round(100 * comp$Test / rowSums(comp)) else rep(NA, nrow(comp))
    explain_box(sprintf("<b>%d clusters</b> were %s. ", r$k, if (is.null(input$aa_k) || input$aa_k < 2) "selected automatically by maximum average silhouette width" else "requested"),
      "Share of Test samples per cluster: ", paste(sprintf("cluster %s = %s%%", rownames(comp), share), collapse = "; "), ". ",
      "Clusters dominated by Test samples represent community states that were rare or absent in the reference period - candidate signals of change.")
  })
  output$aa_sil_plot <- renderPlotly({
    r <- clus_res(); if (is.null(r) || all(is.na(r$silhouette$silhouette))) return(empty_plot("Silhouette needs the 'cluster' package."))
    plot_ly(r$silhouette, x = ~k, y = ~silhouette, type = "scatter", mode = "lines+markers", line = list(color = COL_IN, width = 3),
            marker = list(size = 10, color = ifelse(r$silhouette$k == r$k, "#ffd166", COL_IN))) %>% pl_layout(xlab = "k", ylab = "Mean silhouette")
  })

  cor_res <- reactive({
    aa_ready(); v <- input$aa_vars; m <- input$aa_cor_method %||% "spearman"
    if (identical(input$aa_cor_data, "diff")) {
      a <- cor_with_p(aa_ref(), v, m); b <- cor_with_p(rv$test, v, m)
      list(R = b$R - a$R, P = matrix(NA, length(v), length(v), dimnames = list(v, v)), diff = TRUE)
    } else c(cor_with_p(if (identical(input$aa_cor_data, "test")) rv$test else aa_ref(), v, m), diff = FALSE)
  })
  output$aa_cor_plot <- renderPlotly({
    r <- cor_res(); R <- r$R; v <- colnames(R)
    ord <- tryCatch(stats::hclust(stats::as.dist(1 - abs(replace(R, !is.finite(R), 0))))$order, error = function(e) seq_along(v))
    R <- R[ord, ord]; P <- r$P[ord, ord]
    txt <- matrix(sprintf("%s vs %s<br>r = %.2f%s", rep(rownames(R), ncol(R)), rep(colnames(R), each = nrow(R)), as.vector(R),
                          ifelse(is.na(as.vector(P)), "", paste0("<br>p = ", signif(as.vector(P), 2)))), nrow(R))
    p <- plot_ly(x = colnames(R), y = rownames(R), z = R, type = "heatmap", zmin = -1, zmax = 1,
                 colorscale = list(c(0, "#ff4d6d"), c(0.5, "#0b2236"), c(1, "#00c2ff")), text = txt, hoverinfo = "text",
                 colorbar = list(title = if (r$diff) "delta r" else "r"))
    if (!r$diff) {
      sig <- which(P < 0.05 & row(P) != col(P), arr.ind = TRUE)
      if (nrow(sig)) p <- p %>% add_trace(x = colnames(R)[sig[, 2]], y = rownames(R)[sig[, 1]], type = "scatter", mode = "markers",
                                         marker = list(color = "rgba(255,255,255,.85)", size = 5), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE)
    }
    p %>% pl_layout(xlab = NULL, ylab = NULL, xaxis = list(tickangle = -45), yaxis = list(autorange = "reversed"))
  })
  output$aa_cor_plot_explain <- renderUI({
    r <- cor_res(); R <- r$R; R[upper.tri(R, diag = TRUE)] <- NA
    idx <- which(abs(R) == max(abs(R), na.rm = TRUE), arr.ind = TRUE)[1, ]
    lab <- if (r$diff) "change in correlation (Test minus Reference)" else "correlation"
    explain_box(sprintf("Strongest %s: <b>%s</b> and <b>%s</b> (%.2f). ", lab, rownames(R)[idx[1]], colnames(R)[idx[2]], R[idx[1], idx[2]]),
      if (r$diff) "Large positive or negative differences indicate that the relationship between variables has been re-wired - for example a trophic link that weakened, or a new co-limitation. "
      else "Variables are ordered by hierarchical clustering so that co-varying groups sit together. Rank-based methods (Spearman, Kendall) are robust to skewness and outliers. ",
      "Correlation does not imply causation; use the Environment &amp; Drivers module to test candidate drivers.")
  })

  output$aa_temporal_plot <- renderPlotly({
    req(input$aa_temporal_var, rv$ref, rv$test); v <- input$aa_temporal_var
    mk <- function(d, lab) if (!is.null(d) && v %in% names(d) && "Year" %in% names(d)) data.frame(Dataset = lab, Year = d$Year, x = suppressWarnings(as.numeric(d[[v]]))) else NULL
    d <- rbind(mk(rv$ref, "Reference"), mk(rv$test, "Test")); if (is.null(d)) return(empty_plot("Needs a Year column."))
    d <- d[is.finite(d$x) & is.finite(d$Year), ]
    if (!nrow(d)) return(empty_plot("Needs a Year column."))
    a <- d %>% dplyr::group_by(Dataset, Year) %>% dplyr::summarise(med = stats::median(x), q1 = stats::quantile(x, .25), q3 = stats::quantile(x, .75), n = dplyr::n(), .groups = "drop")
    p <- plot_ly()
    for (g in unique(a$Dataset)) {
      s <- a[a$Dataset == g, ]; col <- if (g == "Reference") COL_REF else COL_TEST
      p <- p %>% add_ribbons(data = s, x = ~Year, ymin = ~q1, ymax = ~q3, name = paste(g, "IQR"), fillcolor = grDevices::adjustcolor(col, 0.18),
                             line = list(color = "transparent"), hoverinfo = "skip") %>%
        add_trace(data = s, x = ~Year, y = ~med, type = "scatter", mode = "lines+markers", name = paste(g, "median"),
                  line = list(color = col, width = 3), marker = list(size = 7),
                  text = ~paste0(Year, ": median ", signif(med, 4), " (n = ", n, ")"), hoverinfo = "text")
    }
    p %>% pl_layout(xlab = "Year", ylab = v, yaxis = list(type = if (use_log(d$x)) "log" else "linear"))
  })
  output$aa_temporal_plot_explain <- renderUI({
    req(input$aa_temporal_var, rv$test); v <- input$aa_temporal_var
    d <- rbind(if (!is.null(rv$ref)) data.frame(Year = rv$ref$Year, x = rv$ref[[v]]), data.frame(Year = rv$test$Year, x = rv$test[[v]]))
    a <- stats::aggregate(x ~ Year, d, stats::median); mk <- mann_kendall(a$x, a$Year); pt <- pettitt_test(a$x, a$Year)
    explain_box(sprintf("Across all years, the annual median of <b>%s</b> shows: <b>%s</b> (Mann-Kendall tau = %.2f, p %s; Sen's slope %s per year). ",
                        v, tolower(mk$trend), mk$tau, fmt_p(mk$p), signif(mk$sen, 3)),
                if (is.finite(pt$p) && pt$p < 0.05) sprintf("A Pettitt change-point is detected around <b>%s</b> (p %s): mean %s before vs %s after.", pt$time, fmt_p(pt$p), signif(pt$before, 3), signif(pt$after, 3))
                else "No significant change-point is detected (Pettitt test).")
  })
  output$aa_season_plot <- renderPlotly({
    req(input$aa_temporal_var); v <- input$aa_temporal_var
    mk <- function(d, lab) if (!is.null(d) && v %in% names(d) && "Month" %in% names(d)) data.frame(Dataset = lab, Month = d$Month, x = suppressWarnings(as.numeric(d[[v]]))) else NULL
    d <- rbind(mk(rv$ref, "Reference"), mk(rv$test, "Test")); if (is.null(d)) return(empty_plot("Needs a Month or Date column."))
    d <- d[is.finite(d$x) & is.finite(d$Month), ]
    if (!nrow(d)) return(empty_plot("Needs a Month or Date column."))
    a <- d %>% dplyr::group_by(Dataset, Month) %>% dplyr::summarise(med = stats::median(x), .groups = "drop")
    plot_ly(a, x = ~Month, y = ~med, color = ~Dataset, colors = c(COL_REF, COL_TEST), type = "scatter", mode = "lines+markers",
            line = list(shape = "spline", width = 3), marker = list(size = 8)) %>%
      pl_layout(xlab = NULL, ylab = paste("Median", v), xaxis = list(tickvals = 1:12, ticktext = month.abb),
                yaxis = list(type = if (use_log(d$x)) "log" else "linear"))
  })
}

#############################################################################
#  SERVER - PI-EI ANALYSIS
#############################################################################
server_pi <- function(input, output, session, rv, S) {

  need_res <- function() validate(need(!is.null(rv$res), "Run the analysis (sidebar) to see PI-EI results."))
  pts_station <- function(sel) {
    p <- S$points(); if (!is.null(sel) && sel != "__all__") p <- p[p$Station == sel, , drop = FALSE]; p
  }
  observe({
    req(rv$res); st <- sort(unique(rv$res$points$Station))
    ch <- c("All stations pooled" = "__all__", stats::setNames(st, st))
    for (id in c("trend_station", "ted_station")) updateSelectInput(session, id, choices = ch, selected = keep_sel(isolate(input[[id]]), ch, "__all__"))
  })

  # ---------------------------------------------------------- summary
  output$pi_kpis <- renderUI({
    need_res(); r <- rv$res; st <- pi_status(r$PI)
    exp_txt <- sprintf("expected %.2f if Test = Reference", r$p)
    div(class = "kpi-row",
        kpi("Plankton Index (PI)", fmt(r$PI, 3), sprintf("95%% CI %s - %s", fmt(r$ci[1], 3), fmt(r$ci[2], 3)), PI_STATUS_COLOURS[[st]]),
        kpi("Status", st, exp_txt, PI_STATUS_COLOURS[[st]]),
        kpi("Inside / outside", sprintf("%d / %d", r$k, r$n - r$k), sprintf("of %d valid Test observations", r$n)),
        kpi("Binomial test", fmt_p(r$binom_p), if (is.finite(r$binom_p) && r$binom_p < 0.05) "PI differs from p" else "consistent with p"),
        kpi("Reference", format(r$n_ref, big.mark = ","), paste("samples |", r$ref_label)),
        if (!is.null(r$p3)) kpi("3-parameter PI", fmt(r$p3$PI[["Combined"]], 3), paste("rule:", r$p3$rule)),
        { adj <- tryCatch(S$adj_pi(), error = function(e) NULL)
          if (!is.null(adj)) kpi("Season-adjusted PI", fmt(adj$PI, 3), sprintf("CI %s-%s; Test re-weighted to the reference seasonal mix", fmt(adj$lower, 3), fmt(adj$upper, 3))) },
        { m <- tryCatch(S$mdc(), error = function(e) NA)
          if (is.finite(m)) kpi("Detectable change", sprintf("PI < %s", fmt(m, 3)), "detectable with 80% power (alpha 0.05)") })
  })
  output$pi_gauge <- renderPlotly({
    need_res(); r <- rv$res
    plot_ly(type = "indicator", mode = "gauge+number+delta", value = r$PI,
            number = list(valueformat = ".3f", font = list(size = 44, color = "#e3eefb")),
            delta = list(reference = r$p, valueformat = ".3f", increasing = list(color = COL_IN), decreasing = list(color = COL_OUT)),
            gauge = list(axis = list(range = c(0, 1), tickcolor = "#a9c6df"), bar = list(color = "#e3eefb", thickness = 0.25),
                         bgcolor = "rgba(0,0,0,0)", borderwidth = 0,
                         steps = list(list(range = c(0, .3), color = "#e74c3c"), list(range = c(.3, .5), color = "#e67e22"),
                                      list(range = c(.5, .7), color = "#f1c40f"), list(range = c(.7, .85), color = "#2ecc71"),
                                      list(range = c(.85, .95), color = "#1f78ff"), list(range = c(.95, 1), color = "#00b4d8")),
                         threshold = list(line = list(color = "#ffd166", width = 4), thickness = 0.8, value = r$p))) %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", font = PL_FONT, margin = list(t = 30, b = 10, l = 30, r = 30)) %>% config(displaylogo = FALSE)
  })
  output$pi_stats_tbl <- renderDT({
    need_res(); r <- rv$res; pir <- r$pi
    d <- data.frame(Statistic = c("PI (proportion inside)", "Wilson 95% CI", "Points inside", "Points outside", "Expected inside (n x p)",
                                  "Binomial p-value (H0: PI = p)", "Chi-square p-value", "Envelope method", "Envelope construction", "Envelope area (log units)",
                                  "Reference points", "Parameters", "Background constant", "Data completeness"),
                    Value = c(fmt(r$PI, 4), paste(fmt(r$ci, 3), collapse = " - "), r$k, r$n - r$k, fmt(r$n * r$p, 1), fmt_p(r$binom_p),
                              fmt_p(pir$chi_square_pvalue), r$envelope$method, r$expansion, fmt(r$envelope$hull_area, 3), r$n_ref,
                              paste(c(r$param1, r$param2, if (nzchar(r$param3)) r$param3), collapse = " | "), r$bg, paste0(fmt(100 * pir$data_completeness, 1), "%")))
    DT::datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })
  output$pi_summary_explain <- renderUI({
    need_res(); r <- rv$res
    dir <- if (r$PI < r$p - 0.02) "fewer than" else if (r$PI > r$p + 0.02) "more than" else "about as many as"
    explain_box(sprintf("The PI is the share of Test observations that fall inside the reference envelope built from <b>%s</b> vs <b>%s</b> (log scale). ", r$param1, r$param2),
      sprintf("<b>%.1f%%</b> of %d Test observations lie inside it - %s the %.0f%% expected if the community had not changed. ", 100 * r$PI, r$n, dir, 100 * r$p),
      if (is.finite(r$binom_p) && r$binom_p < 0.05) "The exact binomial test indicates a <b>statistically significant departure</b> from reference conditions. "
      else "The binomial test does not detect a significant departure from reference conditions. ",
      if (r$expansion == "clip") "<br/><i>Note:</i> with the v3 default envelope (convex hull) the reference itself is 100% inside, so a PI equal to p is not the null expectation. Use <b>Hull peeling</b> in the sidebar for an envelope whose coverage equals p." else "")
  })

  # ---------------------------------------------------------- envelope plot
  output$envelope_plot <- renderPlotly({
    need_res(); r <- rv$res; ref <- r$processed$reference; pts <- r$points
    tst <- r$processed$test; tst$inside <- pts$inside_p12; tst$Station <- pts$Station; tst$Season <- as.character(pts$Season)
    hull <- as.data.frame(r$envelope$hull); names(hull) <- c("x", "y")
    back <- function(v) exp(v) - (r$bg %||% 0)
    all_x <- c(ref$y1, tst$y1); all_y <- c(ref$y2, tst$y2)
    rx <- range(all_x, finite = TRUE); ry <- range(all_y, finite = TRUE)
    lims <- c(rx[1] - 0.08 * diff(rx), rx[2] + 0.08 * diff(rx), ry[1] - 0.08 * diff(ry), ry[2] + 0.08 * diff(ry))
    p <- plot_ly()
    if (isTRUE(input$show_contours)) {
      kd <- kde_grid(ref$y1, ref$y2, n = 90, lims = lims)
      if (!is.null(kd)) {
        cs <- switch(input$contour_scale %||% "ocean", ocean = OCEAN_SCALE, ice = ICE_SCALE, teal = TEAL_SCALE, input$contour_scale)
        z <- t(kd$z); z[z < max(z) * 0.01] <- NA
        p <- p %>% add_contour(x = kd$x, y = kd$y, z = z, name = "Reference density", colorscale = cs,
                               opacity = input$contour_opacity %||% 0.55, ncontours = input$contour_levels %||% 12, showscale = FALSE,
                               contours = list(coloring = input$contour_type %||% "fill", showlines = (input$contour_type %||% "fill") != "heatmap"),
                               line = list(width = 0.6, color = "rgba(255,255,255,0.25)"), hoverinfo = "skip")
      }
    }
    if (isTRUE(input$show_envelope)) {
      p <- p %>% add_trace(data = hull, x = ~x, y = ~y, type = "scatter", mode = "lines", fill = "toself",
                           fillcolor = "rgba(46,230,166,0.06)", line = list(color = COL_IN, width = 2.5),
                           name = sprintf("Reference envelope (p = %.2f)", r$p), hoverinfo = "name")
    }
    if (isTRUE(input$show_ref_points)) {
      p <- p %>% add_trace(data = ref, x = ~y1, y = ~y2, type = "scatter", mode = "markers", name = "Reference",
                           marker = list(color = "rgba(0,194,255,0.30)", size = max(3, (input$pt_size %||% 7) - 3), line = list(width = 0)),
                           text = ~paste0("Reference ", ifelse(is.na(Station), "", Station), " ", ifelse(is.na(Date), "", format(Date)),
                                          "<br>", r$param1, " = ", signif(back(y1), 4), "<br>", r$param2, " = ", signif(back(y2), 4)), hoverinfo = "text")
    }
    hov <- ~paste0("<b>", ifelse(inside, "INSIDE", "OUTSIDE"), "</b> ", ifelse(is.na(Station), "", Station), " ", ifelse(is.na(Date), "", format(Date)),
                   "<br>", r$param1, " = ", signif(back(y1), 4), "<br>", r$param2, " = ", signif(back(y2), 4))
    sz <- input$pt_size %||% 7; by <- input$test_colour_by %||% "inout"
    if (by == "inout") {
      p <- p %>%
        add_trace(data = tst[tst$inside, ], x = ~y1, y = ~y2, type = "scatter", mode = "markers", name = "Test - inside",
                  marker = list(color = COL_IN, size = sz, symbol = "circle", opacity = 0.85, line = list(color = "#03121e", width = 0.6)),
                  text = hov, hoverinfo = "text") %>%
        add_trace(data = tst[!tst$inside, ], x = ~y1, y = ~y2, type = "scatter", mode = "markers", name = "Test - outside",
                  marker = list(color = COL_OUT, size = sz + 1, symbol = "diamond", opacity = 0.95, line = list(color = "#ffffff", width = 0.8)),
                  text = hov, hoverinfo = "text")
    } else if (by == "Year") {
      p <- p %>% add_trace(data = tst, x = ~y1, y = ~y2, type = "scatter", mode = "markers", name = "Test",
                           marker = list(color = ~Year, colorscale = "Plasma", size = sz, showscale = TRUE, colorbar = list(title = "Year", len = 0.5),
                                         symbol = ifelse(tst$inside, "circle", "diamond"), line = list(color = "#fff", width = 0.4)),
                           text = hov, hoverinfo = "text")
    } else {
      grp <- as.character(tst[[by]]); grp[is.na(grp)] <- "n/a"; tst$grp <- grp
      lev <- if (by == "Season") intersect(c("Winter", "Spring", "Summer", "Autumn", "n/a"), unique(grp)) else sort(unique(grp))
      pal <- if (by == "Season") c(Winter = "#4cc9f0", Spring = "#2ee6a6", Summer = "#ffd166", Autumn = "#ff8c42", `n/a` = "#888888") else
        stats::setNames(grDevices::hcl.colors(length(lev), "Dynamic"), lev)
      for (g in lev) {
        tg <- tst[tst$grp == g, , drop = FALSE]
        p <- p %>% add_trace(data = tg, x = ~y1, y = ~y2, type = "scatter", mode = "markers", name = g,
                             marker = list(size = sz, color = pal[[g]], symbol = ifelse(tg$inside, "circle", "diamond"), line = list(color = "#fff", width = 0.4)),
                             text = hov, hoverinfo = "text")
      }
    }
    cr <- colMeans(ref[, c("y1", "y2")]); ct <- colMeans(tst[, c("y1", "y2")])
    p <- p %>%
      add_trace(x = cr[1], y = cr[2], type = "scatter", mode = "markers", name = "Reference centroid",
                marker = list(symbol = "star", size = 18, color = COL_REF, line = list(color = "#fff", width = 1.5))) %>%
      add_trace(x = ct[1], y = ct[2], type = "scatter", mode = "markers", name = "Test centroid",
                marker = list(symbol = "star", size = 18, color = COL_TEST, line = list(color = "#fff", width = 1.5))) %>%
      add_annotations(x = ct[1], y = ct[2], ax = cr[1], ay = cr[2], xref = "x", yref = "y", axref = "x", ayref = "y", text = "",
                      showarrow = TRUE, arrowhead = 3, arrowsize = 1.4, arrowwidth = 2, arrowcolor = "#ffd166") %>%
      add_annotations(x = 0.01, y = 0.99, xref = "paper", yref = "paper", xanchor = "left", yanchor = "top", showarrow = FALSE,
                      text = sprintf("<b>PI = %.3f</b>  [%.3f-%.3f]<br>%d inside | %d outside", r$PI, r$ci[1], r$ci[2], r$k, r$n - r$k),
                      bgcolor = "rgba(4,16,25,.8)", bordercolor = COL_IN, borderpad = 6, font = list(color = "#e3eefb", size = 13))
    p %>% pl_layout(xlab = sprintf("log(%s + c)", r$param1), ylab = sprintf("log(%s + c)", r$param2),
                    xaxis = list(range = lims[1:2]), yaxis = list(range = lims[3:4]), legend = list(orientation = "h", y = -0.12))
  })
  outside_profile <- reactive({
    need_res(); r <- rv$res; ref <- r$processed$reference; tst <- r$processed$test; out <- tst[!r$points$inside_p12, ]
    if (!nrow(out)) return(NULL)
    cr <- colMeans(ref[, c("y1", "y2")])
    list(n = nrow(out), hi1 = mean(out$y1 > cr[1]), hi2 = mean(out$y2 > cr[2]),
         shift = colMeans(tst[, c("y1", "y2")]) - cr)
  })
  output$envelope_plot_explain <- renderUI({
    need_res(); r <- rv$res; op <- outside_profile()
    explain_box("Filled contours show where reference observations are densest; the green line is the reference envelope. Green circles are Test observations inside it, red diamonds those outside. The yellow arrow joins the reference and Test centroids. ",
      if (!is.null(op)) sprintf("Of the %d observations outside, %.0f%% have <b>higher %s</b> and %.0f%% have <b>higher %s</b> than the reference centroid. ",
                                op$n, 100 * op$hi1, r$param1, 100 * op$hi2, r$param2) else "All Test observations are inside the envelope. ",
      if (!is.null(op)) sprintf("On average the Test community has shifted by %+.2f log units in %s (x %.2f) and %+.2f in %s (x %.2f).",
                                op$shift[1], r$param1, exp(op$shift[1]), op$shift[2], r$param2, exp(op$shift[2])) else "")
  })
  output$envelope_facts <- renderUI({
    need_res(); r <- rv$res; e <- r$envelope
    tags$table(class = "table table-sm", style = "font-size:.85rem;",
      tags$tbody(
        tags$tr(tags$td("Method"), tags$td(e$method)), tags$tr(tags$td("Construction"), tags$td(r$expansion)),
        tags$tr(tags$td("Hull vertices"), tags$td(e$n_hull_points %||% "-")), tags$tr(tags$td("Area (log units)"), tags$td(fmt(e$hull_area, 3))),
        tags$tr(tags$td("Reference points"), tags$td(e$n_valid_points)),
        tags$tr(tags$td("Reference inside"), tags$td(sprintf("%.1f%%", 100 * mean(pip(r$processed$reference$y1, r$processed$reference$y2, e$hull))))),
        tags$tr(tags$td("Test inside"), tags$td(sprintf("%.1f%%", 100 * r$PI))),
        if (!is.null(e$fallback_reason)) tags$tr(tags$td("Note"), tags$td(e$fallback_reason))))
  })

  # 3-parameter view
  output$envelope_3d <- renderPlotly({
    need_res(); r <- rv$res; validate(need(!is.null(r$p3), "Choose Parameter 3 and re-run the analysis."))
    ref <- r$processed$reference; tst <- r$processed$test; tst$inside <- r$points$inside
    plot_ly() %>%
      add_trace(data = ref, x = ~y1, y = ~y2, z = ~y3, type = "mesh3d", alphahull = 0, opacity = 0.18, color = I(COL_IN), name = "Reference hull", hoverinfo = "skip") %>%
      add_trace(data = ref, x = ~y1, y = ~y2, z = ~y3, type = "scatter3d", mode = "markers", name = "Reference", marker = list(size = 2.5, color = COL_REF, opacity = 0.5)) %>%
      add_trace(data = tst, x = ~y1, y = ~y2, z = ~y3, type = "scatter3d", mode = "markers", name = "Test",
                marker = list(size = 3.5, color = ifelse(tst$inside, COL_IN, COL_OUT), opacity = 0.9)) %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", font = PL_FONT,
             scene = list(xaxis = list(title = r$param1, gridcolor = PL_GRID), yaxis = list(title = r$param2, gridcolor = PL_GRID),
                          zaxis = list(title = r$param3, gridcolor = PL_GRID), bgcolor = "rgba(0,0,0,0)")) %>% config(displaylogo = FALSE)
  })
  output$pairwise_tbl <- renderDT({
    need_res(); r <- rv$res; req(r$p3)
    d <- data.frame(Plane = c(paste(r$param1, "x", r$param2), paste(r$param1, "x", r$param3), paste(r$param2, "x", r$param3), "Combined"),
                    PI = round(unname(r$p3$PI), 4))
    DT::datatable(d, rownames = FALSE, options = list(dom = "t"))
  })
  output$pairwise_explain <- renderUI({
    need_res(); r <- rv$res; req(r$p3)
    explain_box(sprintf("Three reference envelopes are built, one per pair of parameters. The combined PI uses the rule <b>%s</b>. ",
                        switch(r$p3$rule, all = "inside in all three planes (most conservative)", majority = "inside in at least two of three planes",
                               separate = "report separately (headline PI = Parameter 1 x 2)")),
                "The plane with the lowest PI points to the pair of parameters whose relationship has changed most.")
  })

  # ---------------------------------------------------------- trend analysis
  trend_data <- reactive({
    need_res(); pts <- pts_station(input$trend_station)
    sc <- input$trend_scale %||% "annual"
    d <- switch(sc,
      annual = { a <- pi_by_group(pts, "Year"); if (!is.null(a)) a$t <- a$Year; a },
      season = { a <- pi_by_group(pts, c("Year", "Season")); if (!is.null(a)) a$t <- a$Year; a },
      climatology = { a <- pi_by_group(pts, "Month"); if (!is.null(a)) a$t <- a$Month; a },
      monthly = { a <- pi_by_group(pts, c("Year", "Month")); if (!is.null(a)) a$t <- a$Year + (a$Month - 0.5) / 12; a })
    d
  })
  add_smoother <- function(p, d, col, nm, ci = TRUE) {
    sm <- input$trend_smoother %||% "sen"; if (sm == "none" || nrow(d) < 4) return(p)
    tt <- seq(min(d$t), max(d$t), length.out = 100)
    if (sm == "sen") {
      mk <- mann_kendall(d$PI, d$t)
      p <- p %>% add_trace(x = tt, y = mk$intercept + mk$sen * tt, type = "scatter", mode = "lines", name = paste(nm, "Sen trend"),
                           line = list(color = col, width = 2.5, dash = "dash"),
                           hovertemplate = sprintf("Sen slope %.4f / yr, MK p %s<extra></extra>", mk$sen, fmt_p(mk$p)))
    } else {
      fit <- if (sm == "lm") stats::lm(PI ~ t, d, weights = n) else stats::loess(PI ~ t, d, weights = n, span = 0.75)
      pr <- stats::predict(fit, data.frame(t = tt), se = TRUE)
      fitv <- if (sm == "lm") pr$fit else pr$fit; se <- pr$se.fit
      if (ci) p <- p %>% add_ribbons(x = tt, ymin = fitv - 1.96 * se, ymax = fitv + 1.96 * se, line = list(color = "transparent"),
                                     fillcolor = grDevices::adjustcolor(col, 0.12), name = paste(nm, "fit CI"), hoverinfo = "skip", showlegend = FALSE)
      p <- p %>% add_trace(x = tt, y = fitv, type = "scatter", mode = "lines", name = paste(nm, if (sm == "lm") "linear fit" else "LOESS"),
                           line = list(color = col, width = 2.5, dash = "dash"))
    }
    p
  }
  output$pi_trend_main <- renderPlotly({
    d <- trend_data(); if (is.null(d) || !nrow(d)) return(empty_plot("No temporal information (Year / Month) in the Test data."))
    sc <- input$trend_scale %||% "annual"; ci <- isTRUE(input$trend_ci)
    size_of <- function(n) if (isTRUE(input$trend_points)) 6 + 14 * sqrt(n / max(d$n)) else 9
    p <- plot_ly()
    bands <- list(list(type = "line", x0 = 0, x1 = 1, xref = "paper", y0 = rv$res$p, y1 = rv$res$p, line = list(color = "#ffd166", dash = "dot", width = 1.5)))
    if (sc == "season") {
      cols <- c(Winter = "#4cc9f0", Spring = "#2ee6a6", Summer = "#ffd166", Autumn = "#ff8c42")
      for (s in levels(droplevels(factor(d$Season, levels = names(cols))))) {
        ds <- d[d$Season == s, ]; ds <- ds[order(ds$t), ]
        if (ci) p <- p %>% add_ribbons(data = ds, x = ~t, ymin = ~PI_lower, ymax = ~PI_upper, fillcolor = grDevices::adjustcolor(cols[[s]], 0.10),
                                       line = list(color = "transparent"), showlegend = FALSE, hoverinfo = "skip")
        p <- p %>% add_trace(data = ds, x = ~t, y = ~PI, type = "scatter", mode = "lines+markers", name = s, line = list(color = cols[[s]], width = 2.5),
                             marker = list(size = size_of(ds$n), color = cols[[s]], line = list(color = "#03121e", width = 1)),
                             text = ~sprintf("%s %d: PI %.3f [%.3f-%.3f], n = %d", Season, Year, PI, PI_lower, PI_upper, n), hoverinfo = "text")
        p <- add_smoother(p, ds, cols[[s]], s, ci = FALSE)
      }
      return(p %>% pl_layout(xlab = "Year", ylab = "PI", yaxis = list(range = c(0, 1.02)), shapes = bands))
    }
    d <- d[order(d$t), ]
    if (ci) p <- p %>% add_ribbons(data = d, x = ~t, ymin = ~PI_lower, ymax = ~PI_upper, fillcolor = "rgba(0,194,255,0.15)",
                                   line = list(color = "transparent"), name = "95% Wilson CI", hoverinfo = "skip")
    lab <- switch(sc, annual = ~sprintf("%d: PI %.3f [%.3f-%.3f], n = %d", Year, PI, PI_lower, PI_upper, n),
                  climatology = ~sprintf("%s: PI %.3f [%.3f-%.3f], n = %d", month.abb[Month], PI, PI_lower, PI_upper, n),
                  monthly = ~sprintf("%d-%s: PI %.3f [%.3f-%.3f], n = %d", Year, month.abb[Month], PI, PI_lower, PI_upper, n))
    p <- p %>% add_trace(data = d, x = ~t, y = ~PI, type = "scatter", mode = if (sc == "monthly") "lines+markers" else "lines+markers", name = "PI",
                         line = list(color = COL_REF, width = if (sc == "monthly") 1.5 else 3, shape = if (sc == "climatology") "spline" else "linear"),
                         marker = list(size = size_of(d$n), color = ~PI, colorscale = list(c(0, COL_OUT), c(0.5, "#f1c40f"), c(1, COL_IN)), cmin = 0, cmax = 1,
                                       line = list(color = "#03121e", width = 1)), text = lab, hoverinfo = "text")
    if (sc != "climatology") p <- add_smoother(p, d, "#ffd166", "", ci)
    xa <- if (sc == "climatology") list(tickvals = 1:12, ticktext = month.abb) else list()
    p %>% pl_layout(xlab = if (sc == "climatology") "Month" else "Year", ylab = "PI (proportion inside envelope)",
                    xaxis = xa, yaxis = list(range = c(0, 1.02)), shapes = bands)
  })
  output$pi_trend_main_explain <- renderUI({
    d <- trend_data(); req(d, nrow(d) >= 3); sc <- input$trend_scale %||% "annual"
    if (sc == "climatology") {
      lo <- d[which.min(d$PI), ]; hi <- d[which.max(d$PI), ]
      return(explain_box(sprintf("Pooled over all years, the PI is lowest in <b>%s</b> (%.3f) and highest in <b>%s</b> (%.3f). ", month.abb[lo$Month], lo$PI, month.abb[hi$Month], hi$PI),
                         "Months with low PI are when the Test community departs most from reference conditions - often the growing season, when enrichment or warming effects are strongest. The dotted line is the envelope p."))
    }
    mk <- mann_kendall(d$PI, d$t); pt <- pettitt_test(d$PI, d$t)
    explain_box(sprintf("%s PI values%s: <b>%s</b> (Kendall tau = %.2f, p %s). Sen's slope = <b>%+.4f per year</b> (95%% CI %s to %s), i.e. %+.1f percentage points per decade. ",
                        switch(sc, annual = "Annual", season = "Seasonal", monthly = "Monthly"),
                        if (input$trend_station != "__all__") paste0(" at ", input$trend_station) else " (all stations pooled)",
                        tolower(mk$trend), mk$tau, fmt_p(mk$p), mk$sen, fmt(mk$sen_lo, 4), fmt(mk$sen_hi, 4), 1000 * mk$sen),
      if (is.finite(pt$p) && pt$p < 0.05) sprintf("A change-point is detected around <b>%s</b> (Pettitt p %s; mean PI %.3f before, %.3f after). ", round(pt$time, 1), fmt_p(pt$p), pt$before, pt$after) else "",
      "Bands are 95% Wilson confidence intervals for each period - wide bands mean few observations. Mann-Kendall / Sen are non-parametric and robust to outliers and non-normal errors.")
  })
  output$pi_trend_tbl <- renderDT({
    need_res(); pts <- pts_station(input$trend_station)
    a <- pi_by_group(pts, "Year"); s <- pi_by_group(pts, c("Year", "Season")); m <- pi_by_group(pts, c("Year", "Month"))
    out <- dplyr::bind_rows(
      if (!is.null(a)) cbind(Scale = "Annual", trend_table(a, "PI", "Year")),
      if (!is.null(s)) cbind(Scale = "Seasonal", trend_table(s, "PI", "Year", "Season")),
      if (!is.null(m)) { m$t <- m$Year + (m$Month - 0.5) / 12; cbind(Scale = "Monthly series", trend_table(m, "PI", "t")) })
    if (!is.null(m) && length(unique(m$Year)) >= 3) {
      sk <- seasonal_kendall(m$PI, m$Year, m$Month)
      if (is.finite(sk$p)) {
        out <- dplyr::bind_rows(out, data.frame(Scale = "Seasonal Kendall (monthly)", Group = "all months", `N periods` = nrow(m),
                                                Mean = signif(mean(m$PI), 4), `Sen slope / yr` = signif(sk$sen, 4), `MK p-value` = signif(sk$p, 4),
                                                Trend = sk$trend, check.names = FALSE, stringsAsFactors = FALSE))
      }
    }
    dt_table(out, page = 10)
  })
  output$pi_season_heat <- renderPlotly({
    need_res(); d <- pi_by_group(pts_station(input$trend_station), c("Year", "Season"))
    if (is.null(d)) return(empty_plot("Needs Year and Month information."))
    plot_ly(d, x = ~Year, y = ~Season, z = ~PI, type = "heatmap", zmin = 0, zmax = 1,
            colorscale = list(c(0, COL_OUT), c(0.5, "#f1c40f"), c(1, COL_IN)),
            text = ~sprintf("%s %d<br>PI %.3f (n = %d)", Season, Year, PI, n), hoverinfo = "text") %>% pl_layout(xlab = "Year", ylab = NULL)
  })
  output$pi_decomp <- renderPlotly({
    need_res(); d <- pi_by_group(pts_station(input$trend_station), c("Year", "Month"))
    if (is.null(d) || nrow(d) < 24) return(empty_plot("Decomposition needs at least 24 months of data."))
    full <- expand.grid(Month = 1:12, Year = seq(min(d$Year), max(d$Year)))
    full <- merge(full, d[, c("Year", "Month", "PI")], all.x = TRUE); full <- full[order(full$Year, full$Month), ]
    if (mean(is.na(full$PI)) > 0.35) return(empty_plot("Too many missing months (>35%) for a reliable decomposition."))
    full$PI <- stats::approx(seq_len(nrow(full)), full$PI, seq_len(nrow(full)), rule = 2)$y
    dec <- tryCatch(stats::stl(stats::ts(full$PI, start = c(min(full$Year), 1), frequency = 12), s.window = "periodic", robust = TRUE), error = function(e) NULL)
    if (is.null(dec)) return(empty_plot("Decomposition failed."))
    tt <- full$Year + (full$Month - 0.5) / 12; cmp <- dec$time.series
    mk <- function(y, nm, col) plot_ly(x = tt, y = as.numeric(y), type = "scatter", mode = "lines", name = nm, line = list(color = col, width = 2)) %>%
      pl_layout(ylab = nm, xlab = NULL)
    subplot(mk(full$PI, "Observed", "#e3eefb"), mk(cmp[, "trend"], "Trend", COL_IN), mk(cmp[, "seasonal"], "Seasonal", "#ffd166"),
            mk(cmp[, "remainder"], "Remainder", "#8fb3d1"), nrows = 4, shareX = TRUE, titleY = TRUE) %>% layout(showlegend = FALSE)
  })

  # ---------------------------------------------------------- station variability
  station_tab <- reactive({
    need_res(); s <- S$station_pi(); sy <- S$station_year_pi(); req(s)
    tr <- if (!is.null(sy)) trend_table(sy, "PI", "Year", "Station") else NULL
    cv <- if (!is.null(sy)) stats::aggregate(PI ~ Station, sy, function(x) 100 * stats::sd(x) / mean(x)) else NULL
    out <- s[, c("Station", "n", "PI", "PI_lower", "PI_upper", "Status", "latitude", "longitude")]
    if (!is.null(cv)) { names(cv)[2] <- "Inter-annual CV %"; out <- merge(out, cv, all.x = TRUE) }
    if (!is.null(tr) && nrow(tr)) out <- merge(out, stats::setNames(tr[, c("Group", "Sen slope / yr", "MK p-value", "Trend")], c("Station", "Sen slope / yr", "MK p-value", "Trend")), all.x = TRUE)
    out[order(out$PI), ]
  })
  output$pi_station_tbl <- renderDT(dt_table(station_tab(), page = 12))
  output$pi_station_forest <- renderPlotly({
    need_res(); s <- S$station_pi(); if (is.null(s)) return(empty_plot("No station information."))
    s <- s[order(s$PI), ]; s$Station <- factor(s$Station, levels = s$Station)
    plot_ly(s, y = ~Station, x = ~PI, type = "scatter", mode = "markers",
            error_x = list(type = "data", symmetric = FALSE, array = ~PI_upper - PI, arrayminus = ~PI - PI_lower, color = "#8fb3d1", thickness = 1.5, width = 4),
            marker = list(size = ~6 + 12 * sqrt(n / max(n)), color = unname(PI_STATUS_COLOURS[s$Status]), line = list(color = "#fff", width = 1)),
            text = ~sprintf("<b>%s</b><br>PI %.3f [%.3f-%.3f]<br>n = %d | %s", Station, PI, PI_lower, PI_upper, n, Status), hoverinfo = "text") %>%
      pl_layout(xlab = "PI", ylab = NULL, xaxis = list(range = c(max(0, min(s$PI_lower, rv$res$p) - 0.05), 1.01)),
                shapes = list(list(type = "line", y0 = 0, y1 = 1, yref = "paper", x0 = rv$res$PI, x1 = rv$res$PI, line = list(color = COL_REF, dash = "dash")),
                              list(type = "line", y0 = 0, y1 = 1, yref = "paper", x0 = rv$res$p, x1 = rv$res$p, line = list(color = "#ffd166", dash = "dot"))))
  })
  output$pi_station_forest_explain <- renderUI({
    s <- station_tab(); req(nrow(s) > 1)
    sig_low <- s$Station[s$PI_upper < rv$res$PI]; sig_hi <- s$Station[s$PI_lower > rv$res$PI]
    het <- tryCatch(stats::chisq.test(cbind(round(s$PI * s$n), s$n - round(s$PI * s$n)))$p.value, error = function(e) NA_real_)
    explain_box(sprintf("Station PI ranges from <b>%.3f</b> (%s) to <b>%.3f</b> (%s). ", min(s$PI), s$Station[which.min(s$PI)], max(s$PI), s$Station[which.max(s$PI)]),
      sprintf("A chi-square test of homogeneity gives p %s, so stations %s. ", fmt_p(het), if (is.finite(het) && het < 0.05) "<b>differ significantly</b>" else "are statistically similar"),
      if (length(sig_low)) sprintf("Clearly below the overall PI (CI entirely below): <b>%s</b>. ", paste(sig_low, collapse = ", ")) else "",
      if (length(sig_hi)) sprintf("Clearly above: <b>%s</b>. ", paste(sig_hi, collapse = ", ")) else "",
      "Dashed blue line = overall PI; dotted yellow = envelope p. Marker size reflects sample size.")
  })
  output$pi_station_heat <- renderPlotly({
    need_res(); d <- S$station_year_pi(); if (is.null(d)) return(empty_plot("Needs Station and Year."))
    plot_ly(d, x = ~Year, y = ~Station, z = ~PI, type = "heatmap", zmin = 0, zmax = 1,
            colorscale = list(c(0, COL_OUT), c(0.5, "#f1c40f"), c(1, COL_IN)),
            text = ~sprintf("%s %d: PI %.3f (n = %d)", Station, Year, PI, n), hoverinfo = "text") %>% pl_layout(xlab = "Year", ylab = NULL)
  })
  output$pi_station_small <- renderPlotly({
    need_res(); d <- S$station_year_pi(); if (is.null(d) || length(unique(d$Year)) < 3) return(empty_plot("Needs at least three years per station."))
    g <- ggplot(d, aes(Year, PI)) +
      geom_ribbon(aes(ymin = PI_lower, ymax = PI_upper), fill = COL_REF, alpha = 0.15) +
      geom_line(colour = COL_REF, linewidth = 0.8) + geom_point(aes(size = n, colour = PI)) +
      geom_smooth(method = "lm", se = FALSE, colour = "#ffd166", linewidth = 0.7, linetype = "dashed", formula = y ~ x) +
      scale_colour_gradientn(colours = c(COL_OUT, "#f1c40f", COL_IN), limits = c(0, 1)) + scale_size(range = c(1, 3.5), guide = "none") +
      facet_wrap(~Station) + coord_cartesian(ylim = c(0, 1)) +
      theme_minimal(base_size = 10) +
      theme(plot.background = element_rect(fill = NA, colour = NA), panel.background = element_rect(fill = NA, colour = NA),
            text = element_text(colour = "#d8e8f8"), axis.text = element_text(colour = "#a9c6df"), strip.text = element_text(colour = "#e3eefb", face = "bold"),
            panel.grid = element_line(colour = "#16324c"), legend.position = "none")
    ggplotly(g, tooltip = c("x", "y", "size")) %>% layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% config(displaylogo = FALSE)
  })

  # ---------------------------------------------------------- temporal envelope dynamics
  ted <- reactive({
    need_res(); r <- rv$res; grp <- input$ted_group %||% "Year"
    src <- if ((input$ted_source %||% "test") == "test") {
      d <- r$processed$test; d$Station <- r$points$Station; d$inside <- r$points$inside_p12; d
    } else { d <- r$processed$reference; d <- fill_station(d); d$inside <- NA; d }
    if (!is.null(input$ted_station) && input$ted_station != "__all__") src <- src[src$Station == input$ted_station, , drop = FALSE]
    src$Season <- as.character(season_of(src$Month))
    src$period <- if (grp == "Month") month.abb[src$Month] else src[[grp]]
    src <- src[!is.na(src$period), , drop = FALSE]
    lev <- if (grp == "Month") month.abb else if (grp == "Season") c("Winter", "Spring", "Summer", "Autumn") else sort(unique(src$period))
    lev <- lev[lev %in% src$period]
    ref_hull <- r$envelope$hull; ref_area <- polygon_area(ref_hull); cr <- colMeans(r$processed$reference[, c("y1", "y2")])
    rx <- range(c(ref_hull[, 1], src$y1), finite = TRUE); ry <- range(c(ref_hull[, 2], src$y2), finite = TRUE)
    gx <- seq(rx[1], rx[2], length.out = 120); gy <- seq(ry[1], ry[2], length.out = 120); G <- expand.grid(x = gx, y = gy)
    in_ref <- pip(G$x, G$y, ref_hull)
    res <- lapply(lev, function(l) {
      s <- src[src$period == l, , drop = FALSE]; if (nrow(s) < 4) return(NULL)
      e <- tryCatch(findEvn(s$y1, s$y2, p = r$p, expansion = r$expansion), error = function(e) NULL); if (is.null(e)) return(NULL)
      in_p <- pip(G$x, G$y, e$hull)
      list(period = l, hull = e$hull, points = s, area = polygon_area(e$hull),
           overlap = if (any(in_p | in_ref)) sum(in_p & in_ref) / sum(in_p | in_ref) else NA_real_,
           shift = sqrt(sum((colMeans(s[, c("y1", "y2")]) - cr)^2)),
           PI = if (all(is.na(s$inside))) NA_real_ else mean(s$inside), n = nrow(s))
    })
    res <- Filter(Negate(is.null), res)
    list(items = res, ref_hull = ref_hull, ref_area = ref_area, grp = grp, lev = vapply(res, function(i) as.character(i$period), ""))
  })
  output$ted_animation <- renderPlotly({
    t <- ted(); if (!length(t$items)) return(empty_plot("Not enough observations per period (need at least 4)."))
    r <- rv$res
    hulls <- do.call(rbind, lapply(t$items, function(i) data.frame(frame = as.character(i$period), x = i$hull[, 1], y = i$hull[, 2])))
    pts <- do.call(rbind, lapply(t$items, function(i) data.frame(frame = as.character(i$period), x = i$points$y1, y = i$points$y2,
                                                               col = ifelse(is.na(i$points$inside), "#4cc9f0", ifelse(i$points$inside, COL_IN, COL_OUT)))))
    lev <- t$lev; hulls$frame <- factor(hulls$frame, levels = lev); pts$frame <- factor(pts$frame, levels = lev)
    rh <- as.data.frame(t$ref_hull); names(rh) <- c("x", "y")
    plot_ly() %>%
      add_trace(data = rh, x = ~x, y = ~y, type = "scatter", mode = "lines", fill = "toself", fillcolor = "rgba(0,194,255,0.10)",
                line = list(color = COL_REF, width = 2), name = "Reference envelope") %>%
      add_trace(data = hulls, x = ~x, y = ~y, frame = ~frame, type = "scatter", mode = "lines", fill = "toself",
                fillcolor = "rgba(255,107,154,0.18)", line = list(color = COL_TEST, width = 2.5), name = "Period envelope") %>%
      add_trace(data = pts, x = ~x, y = ~y, frame = ~frame, type = "scatter", mode = "markers", name = "Observations",
                marker = list(color = ~col, size = 7, line = list(color = "#fff", width = 0.5))) %>%
      pl_layout(xlab = sprintf("log(%s + c)", r$param1), ylab = sprintf("log(%s + c)", r$param2), legend = list(orientation = "h", y = 1.08, x = 0),
                xaxis = list(range = range(c(rh$x, pts$x)) + c(-.2, .2)), yaxis = list(range = range(c(rh$y, pts$y)) + c(-.2, .2))) %>%
      animation_opts(frame = 900, transition = 500, easing = "cubic-in-out", redraw = FALSE) %>%
      animation_slider(currentvalue = list(prefix = paste0(t$grp, ": "), font = list(color = "#e3eefb"))) %>%
      animation_button(x = 0, xanchor = "left", y = -0.12, yanchor = "top")
  })
  output$ted_animation_explain <- renderUI({
    t <- ted(); req(length(t$items))
    m <- do.call(rbind, lapply(t$items, function(i) data.frame(period = as.character(i$period), area = i$area / t$ref_area, overlap = i$overlap, shift = i$shift, PI = i$PI)))
    req(any(is.finite(m$overlap)), any(is.finite(m$shift)))
    lo <- m[which.min(m$overlap), ]; hi <- m[which.max(m$shift), ]
    explain_box(sprintf("Each frame draws the envelope of one %s (pink) over the fixed reference envelope (blue). ", tolower(t$grp)),
      sprintf("Overlap with the reference envelope (Jaccard index) ranges from %.2f to %.2f; it is lowest in <b>%s</b>. The centroid is furthest from the reference in <b>%s</b> (%.2f log units). ",
              min(m$overlap, na.rm = TRUE), max(m$overlap, na.rm = TRUE), lo$period, hi$period, hi$shift),
      sprintf("Period envelopes are on average %.0f%% of the reference envelope area - smaller envelopes can reflect fewer samples as well as a narrower community state.", 100 * mean(m$area, na.rm = TRUE)))
  })
  output$ted_metrics <- renderPlotly({
    t <- ted(); if (!length(t$items)) return(empty_plot())
    m <- do.call(rbind, lapply(t$items, function(i) data.frame(period = as.character(i$period), area = i$area / t$ref_area, overlap = i$overlap, shift = i$shift, PI = i$PI, n = i$n)))
    m$period <- factor(m$period, levels = t$lev)
    mk <- function(y, nm, col) plot_ly(m, x = ~period, y = y, type = "scatter", mode = "lines+markers", name = nm,
                                       line = list(color = col, width = 2.5), marker = list(size = 8, color = col)) %>% pl_layout(ylab = nm, xlab = NULL)
    pl <- list(mk(~area, "Rel. area", "#ffd166"), mk(~overlap, "Overlap", COL_REF), mk(~shift, "Centroid shift", COL_TEST))
    if (any(is.finite(m$PI))) pl <- c(pl, list(mk(~PI, "PI", COL_IN)))
    subplot(pl, nrows = length(pl), shareX = TRUE, titleY = TRUE) %>% layout(showlegend = FALSE)
  })

  # ---------------------------------------------------------- diagnostics
  output$pi_sensitivity <- renderPlotly({
    need_res(); r <- rv$res; ref <- r$processed$reference; tst <- r$processed$test
    ps <- seq(0.5, 0.99, by = 0.035)
    g <- expand.grid(p = ps, method = c("clip", "chisq", "peel"), stringsAsFactors = FALSE)
    g$PI <- mapply(function(p, m) { e <- envelope_pi(ref$y1, ref$y2, tst$y1, tst$y2, p, m); if (is.null(e)) NA else e$PI }, g$p, g$method)
    g$label <- c(clip = "Convex hull (clipped)", chisq = "Chi-square expansion", peel = "Hull peeling")[g$method]
    plot_ly(g, x = ~p, y = ~PI, color = ~label, colors = c(COL_REF, "#ffd166", COL_IN), type = "scatter", mode = "lines+markers",
            line = list(width = 2.5)) %>%
      add_trace(x = r$p, y = r$PI, type = "scatter", mode = "markers", name = "Current setting", inherit = FALSE,
                marker = list(symbol = "star", size = 16, color = "#fff")) %>%
      pl_layout(xlab = "Envelope p", ylab = "PI", yaxis = list(range = c(0, 1.02)),
                shapes = list(list(type = "line", x0 = 0.5, x1 = 0.99, y0 = 0.5, y1 = 0.99, line = list(color = "rgba(255,255,255,.3)", dash = "dot"))))
  })
  output$pi_sensitivity_explain <- renderUI({
    explain_box("The dotted diagonal marks PI = p - the expectation when Test and Reference are equivalent <i>and</i> the envelope truly contains a proportion p of the reference. ",
                "Only <b>hull peeling</b> achieves that coverage; convex-hull envelopes contain all reference points, so PI values near 1 are expected for them. ",
                "A PI curve that stays below the diagonal across a wide range of p is robust evidence of change, independent of the exact envelope setting.")
  })
  boot_res <- reactive({
    need_res(); pts <- S$points(); pts <- pts[pts$valid, ]; set.seed(321); B <- 1000
    iid <- replicate(B, mean(sample(pts$inside, replace = TRUE)))
    st <- split(pts$inside, pts$Station)
    blk <- if (length(st) > 2) replicate(B, { s <- sample(names(st), replace = TRUE); mean(unlist(st[s])) }) else NULL
    list(iid = iid, block = blk)
  })
  output$pi_bootstrap <- renderPlotly({
    b <- boot_res(); p <- plot_ly(alpha = 0.6) %>% add_histogram(x = b$iid, name = "Observation bootstrap", marker = list(color = COL_REF), nbinsx = 50)
    if (!is.null(b$block)) p <- p %>% add_histogram(x = b$block, name = "Station-block bootstrap", marker = list(color = COL_TEST), nbinsx = 50)
    p %>% layout(barmode = "overlay") %>%
      pl_layout(xlab = "PI", ylab = "Bootstrap draws", shapes = list(list(type = "line", x0 = rv$res$PI, x1 = rv$res$PI, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#ffd166", width = 2))))
  })
  output$pi_bootstrap_explain <- renderUI({
    b <- boot_res(); q1 <- stats::quantile(b$iid, c(.025, .975))
    q2 <- if (!is.null(b$block)) stats::quantile(b$block, c(.025, .975)) else NULL
    explain_box(sprintf("Resampling individual observations gives a 95%% interval of <b>%.3f-%.3f</b>. ", q1[1], q1[2]),
      if (!is.null(q2)) sprintf("Resampling whole stations (which respects the fact that samples from one station are not independent) gives <b>%.3f-%.3f</b>. ", q2[1], q2[2]) else "",
      if (!is.null(q2) && diff(q2) > 1.5 * diff(q1)) "The station-block interval is much wider: <b>between-station heterogeneity dominates uncertainty</b>, and the observation-level interval is over-optimistic." else
        "Both intervals are similar, so pseudo-replication within stations has little effect on the uncertainty.")
  })
  output$pi_influence <- renderPlotly({
    need_res(); pts <- S$points(); pts <- pts[pts$valid, ]; st <- unique(pts$Station)
    if (length(st) < 3) return(empty_plot("Needs at least three stations."))
    d <- data.frame(Station = st, delta = vapply(st, function(s) mean(pts$inside[pts$Station != s]) - rv$res$PI, numeric(1)))
    d <- d[order(d$delta), ]; d$Station <- factor(d$Station, levels = d$Station)
    plot_ly(d, x = ~Station, y = ~delta, type = "bar", marker = list(color = ifelse(d$delta > 0, COL_IN, COL_OUT)),
            hovertemplate = "Without %{x}: PI changes by %{y:+.4f}<extra></extra>") %>% pl_layout(xlab = NULL, ylab = "Change in overall PI")
  })
  output$pi_influence_explain <- renderUI({
    need_res(); pts <- S$points(); pts <- pts[pts$valid, ]; st <- unique(pts$Station); req(length(st) >= 3)
    d <- vapply(st, function(s) mean(pts$inside[pts$Station != s]) - rv$res$PI, numeric(1))
    explain_box(sprintf("Removing <b>%s</b> would %s the overall PI the most (%+.4f). ", names(which.max(abs(d))), if (d[which.max(abs(d))] > 0) "raise" else "lower", d[which.max(abs(d))]),
                if (max(abs(d)) > 0.05) "At least one station strongly influences the overall result - report station-level PI alongside the pooled value." else "No single station dominates the overall PI; the pooled result is robust.")
  })
}

#############################################################################
#  SERVER - v4.1 ADDITIONS: diagnostics, insight engine, pipeline bar, Learning Lab
#############################################################################
server_plus <- function(input, output, session, rv, S) {

  # ---------------------------------------------------------- shared diagnostics
  S$coverage <- reactive({
    req(rv$res); rp <- rv$res$processed$reference
    if (!"Month" %in% names(rp)) return(NULL)
    season_coverage(rp$Month, rv$res$points$Month)
  })
  S$adj_pi <- reactive({ req(rv$res); rp <- rv$res$processed$reference; if (!"Month" %in% names(rp)) return(NULL); season_adjusted_pi(rv$res$points, rp$Month) })
  S$ref_stab <- reactive({ req(rv$res); reference_stability(rv$res$processed$reference, rv$res$param1, rv$res$param2) })
  S$mdc <- reactive({ req(rv$res); pi_min_detectable(rv$res$n, rv$res$p) })

  S$insights <- reactive({
    ctx <- list(res = rv$res, eqr = rv$eqr, ml = rv$ml)
    if (!is.null(rv$res)) {
      ctx$annual_pi <- tryCatch(S$annual_pi(), error = function(e) NULL)
      ctx$station_pi <- tryCatch(S$station_pi(), error = function(e) NULL)
      ctx$stations <- tryCatch(S$stations(), error = function(e) NULL)
      ctx$coverage <- tryCatch(S$coverage(), error = function(e) NULL)
      ctx$adj <- tryCatch(S$adj_pi(), error = function(e) NULL)
      ctx$stability <- tryCatch(S$ref_stab(), error = function(e) NULL)
      ctx$mdc <- tryCatch(S$mdc(), error = function(e) NA)
    }
    if (!is.null(rv$ref) && !is.null(rv$test)) {
      v <- tryCatch(S$common_numeric(), error = function(e) character(0))
      if (length(v) >= 2) {
        ctx$shift <- tryCatch(compare_groups(S$ref_period_data(), rv$test, v), error = function(e) NULL)
        rs <- tryCatch(robust_summary(rv$test, v, "log_iqr"), error = function(e) NULL)
        if (!is.null(rs) && nrow(rs)) ctx$outlier_rate <- sum(rs$Outliers) / max(1, sum(rs$N))
      }
    }
    generate_insights(ctx)
  })

  # ---------------------------------------------------------- parameter-pair advisor
  observeEvent(input$suggest_pairs, {
    if (is.null(rv$ref) || is.null(rv$test)) { showNotification("Load Reference and Test data first.", type = "warning"); return() }
    v <- S$common_numeric(); tx <- guess_taxa_vars(v); if (length(tx) < 2) tx <- v
    tab <- withProgress(message = "Screening parameter pairs", value = 0.3,
                        suggest_parameter_pairs(S$ref_period_data(), rv$test, tx, input$envelope_p %||% 0.9, input$bg_conc %||% 0.001))
    rv$pair_tab <- tab
    if (is.null(tab)) { showNotification("Not enough data to screen parameter pairs.", type = "warning"); return() }
    showModal(modalDialog(title = tagList(icon("wand-magic-sparkles"), " Parameter-pair advisor"), size = "xl", easyClose = TRUE,
      p("Each pair of candidate taxa (up to 10) is screened with a peeled envelope (coverage = p). Pairs are ranked by how far the Test data depart from the reference (|PI - p|), ",
        "down-weighting strongly collinear pairs and pairs with few observations. Choose pairs that are also ecologically meaningful (e.g. functional groups)."),
      DTOutput("pair_tbl"),
      footer = tagList(actionButton("use_top_pair", "Use the top-ranked pair", class = "btn-primary"), modalButton("Close"))))
  })
  output$pair_tbl <- renderDT({ req(rv$pair_tab); DT::datatable(rv$pair_tab, rownames = FALSE, options = list(pageLength = 8, dom = "tip", scrollX = TRUE)) })
  observeEvent(input$use_top_pair, {
    t <- rv$pair_tab; req(t, nrow(t))
    updateSelectInput(session, "param1", selected = t$Parameter_1[1]); updateSelectInput(session, "param2", selected = t$Parameter_2[1])
    removeModal(); showNotification(sprintf("Parameters set to %s x %s. Press Run analysis.", t$Parameter_1[1], t$Parameter_2[1]), type = "message")
  })

  # ---------------------------------------------------------- pipeline bar
  output$pipeline_bar <- renderUI({
    if (identical(input$main_nav, "home")) return(NULL)
    steps <- list(
      list("Data", !is.null(rv$ref) && !is.null(rv$test), "data_import"),
      list("Quality", isTRUE(rv$qc_seen) || any(grepl("winsoris|removed|replaced by median|set to NA|reverted", rv$ql_log)), "data_quality"),
      list("Reference", !is.null(rv$ref), "data_overview"),
      list("PI-EI", !is.null(rv$res), "piei"),
      list("EQR", !is.null(rv$eqr), "eqr"),
      list("Spatial", !is.null(rv$res), "spatial"),
      list("Drivers", !is.null(rv$ml), "environment"),
      list("Insights", !is.null(rv$res), "insights"))
    demo <- isTRUE(rv$demo_ref) || isTRUE(rv$demo_test)
    div(class = "pipeline",
        lapply(seq_along(steps), function(i) {
          s <- steps[[i]]
          tags$a(class = paste("pipe-step", if (isTRUE(s[[2]])) "done" else "todo"), href = "#",
                 onclick = sprintf("Shiny.setInputValue('goto_tab', '%s', {priority: 'event'}); return false;", s[[3]]),
                 span(class = "pipe-dot", if (isTRUE(s[[2]])) icon("check") else i), span(class = "pipe-label", s[[1]]))
        }),
        if (demo) span(class = "status-pill status-demo", style = "margin-left:auto;", icon("flask"), "Synthetic demo data"))
  })
  observeEvent(input$goto_tab, nav_select("main_nav", input$goto_tab))
  observeEvent(input$main_nav, if (identical(input$main_nav, "data_quality") && !is.null(rv$ref)) rv$qc_seen <- TRUE)

  # ---------------------------------------------------------- insights page
  output$insight_kpis <- renderUI({
    if (is.null(rv$res)) return(explain_box("Load data and press <b>Run analysis</b>. The insight engine then reads every result - PI, trends, change-points, sampling design, power, stations, EQR, drivers - and ranks what matters most.", title = "How Insights work"))
    r <- rv$res; ins <- S$insights(); e <- rv$eqr$assess
    n_alert <- if (is.null(ins)) 0 else sum(ins$level == "alert"); n_warn <- if (is.null(ins)) 0 else sum(ins$level == "warning")
    adj <- tryCatch(S$adj_pi(), error = function(e) NULL)
    div(class = "kpi-row",
        kpi("Plankton Index", fmt(r$PI, 3), sprintf("%s | CI %s-%s", pi_status(r$PI), fmt(r$ci[1], 3), fmt(r$ci[2], 3)), PI_STATUS_COLOURS[[pi_status(r$PI)]]),
        kpi("Season-adjusted PI", if (is.null(adj)) "n/a" else fmt(adj$PI, 3), if (is.null(adj)) "needs Month information" else sprintf("effective n %.0f", adj$n_eff)),
        kpi("EQR", if (is.null(e)) "-" else fmt(e$eqr, 3), if (is.null(e)) "not computed" else sprintf("%s, %.0f%% confidence", e$class, 100 * e$confidence),
            if (!is.null(e)) EQR_CLASS_COLOURS[[e$class]] else NULL),
        kpi("Alerts", n_alert, "findings that need attention", if (n_alert) "#ff4d6d" else "#2ee6a6"),
        kpi("Warnings", n_warn, "caveats affecting interpretation", if (n_warn) "#ffb703" else "#2ee6a6"))
  })
  output$insight_cards <- renderUI({
    ins <- S$insights(); if (is.null(ins)) return(NULL)
    if (!is.null(input$insight_filter) && input$insight_filter != "all") ins <- ins[ins$level == input$insight_filter, , drop = FALSE]
    if (!nrow(ins)) return(p("No findings at this level."))
    ic <- c(alert = "triangle-exclamation", warning = "circle-exclamation", info = "circle-info", success = "circle-check")
    div(class = "insight-grid", lapply(seq_len(nrow(ins)), function(i) {
      x <- ins[i, ]
      div(class = paste("insight", x$level),
          div(class = "insight-head", icon(ic[[x$level]]), span(class = "insight-area", x$area)),
          h5(x$title), p(HTML(x$text)),
          if (nzchar(x$tab)) tags$a(href = "#", class = "insight-go", onclick = sprintf("Shiny.setInputValue('goto_tab', '%s', {priority: 'event'}); return false;", x$tab),
                                   "Open module ", icon("arrow-right")))
    }))
  })

  # ---------------------------------------------------------- diagnostics outputs
  output$pi_coverage <- renderPlotly({
    req(rv$res); cv <- S$coverage(); if (is.null(cv)) return(empty_plot("Needs Month information in both datasets."))
    sh <- cv$shares; d <- data.frame(Season = rep(colnames(sh), 2), Dataset = rep(rownames(sh), each = ncol(sh)), Share = as.vector(t(sh)))
    plot_ly(d, x = ~Season, y = ~Share, color = ~Dataset, colors = c(COL_REF, COL_TEST), type = "bar",
            hovertemplate = "%{x}: %{y:.1%}<extra>%{fullData.name}</extra>") %>%
      pl_layout(xlab = NULL, ylab = "Share of samples", yaxis = list(tickformat = ".0%"))
  })
  output$pi_coverage_explain <- renderUI({
    req(rv$res); cv <- S$coverage(); adj <- S$adj_pi(); req(cv)
    explain_box(sprintf("Seasonal mix of samples: chi-square p %s, Cramer's V %.2f - %s. ", fmt_p(cv$p), cv$cramers_v,
                        if (cv$mismatch) "<b>the two datasets were sampled in different seasons</b>" else "seasonal sampling is comparable"),
                if (!is.null(adj)) sprintf("Re-weighting Test samples to the reference seasonal mix gives a <b>season-adjusted PI of %.3f</b> (95%% CI %.3f-%.3f, effective n %.0f) versus %.3f unadjusted. ",
                                           adj$PI, adj$lower, adj$upper, adj$n_eff, adj$PI_raw) else "",
                "A large difference means part of the apparent change is caused by when samples were taken rather than by the community itself.")
  })
  output$pi_refstab <- renderPlotly({
    req(rv$res); s <- S$ref_stab(); if (is.null(s$annual)) return(empty_plot(s$text %||% "Needs Year information."))
    a <- s$annual
    plot_ly(a, x = ~Year) %>%
      add_trace(y = ~y1, type = "scatter", mode = "lines+markers", name = rv$res$param1, line = list(color = COL_REF, width = 3)) %>%
      add_trace(y = ~y2, type = "scatter", mode = "lines+markers", name = rv$res$param2, line = list(color = "#ffd166", width = 3)) %>%
      pl_layout(xlab = "Reference year", ylab = "Annual median, log(x + c)", legend = list(orientation = "h", y = 1.12))
  })
  output$pi_refstab_explain <- renderUI({
    req(rv$res); s <- S$ref_stab(); req(s)
    explain_box(s$text, if (!is.null(s$mk1)) sprintf(" %s: Sen %+.3f / yr (p %s); %s: Sen %+.3f / yr (p %s).", rv$res$param1, s$mk1$sen, fmt_p(s$mk1$p), rv$res$param2, s$mk2$sen, fmt_p(s$mk2$p)) else "",
                " A reference period that drifts blurs the envelope and makes the PI less sensitive.")
  })
  output$pi_power <- renderPlotly({
    req(rv$res); r <- rv$res
    nn <- unique(round(exp(seq(log(20), log(max(5000, 3 * r$n)), length.out = 60))))
    m <- vapply(nn, function(n) pi_min_detectable(n, r$p), numeric(1))
    plot_ly(x = nn, y = m, type = "scatter", mode = "lines", line = list(color = COL_IN, width = 3), name = "Minimum detectable PI") %>%
      add_trace(x = r$n, y = S$mdc(), type = "scatter", mode = "markers", marker = list(size = 16, symbol = "star", color = "#ffd166"), name = "Your data", inherit = FALSE) %>%
      pl_layout(xlab = "Number of Test observations (log scale)", ylab = "Lowest PI detectable vs p", xaxis = list(type = "log"), legend = list(orientation = "h", y = 1.12),
                shapes = list(list(type = "line", x0 = min(nn), x1 = max(nn), y0 = r$p, y1 = r$p, line = list(color = "#fff", dash = "dot"))))
  })
  output$pi_power_explain <- renderUI({
    req(rv$res); r <- rv$res; m <- S$mdc()
    explain_box(sprintf("With <b>%d</b> Test observations, a true PI of <b>%.3f</b> or lower (a drop of %.1f points from p = %.2f) is detected with 80%% power at alpha = 0.05. ",
                        r$n, m, 100 * (r$p - m), r$p),
                sprintf("Halving the sample size would raise that threshold to %.3f; doubling it would lower it to %.3f. ", pi_min_detectable(r$n / 2, r$p), pi_min_detectable(r$n * 2, r$p)),
                "Use this curve to plan monitoring effort. Repeated samples at the same station carry less information than independent ones, so treat it as optimistic.")
  })

  # ---------------------------------------------------------- Learning Lab: PI simulator
  lab_sim <- reactive({
    input$lab_resample
    set.seed(input$lab_seed %||% 1 + (input$lab_resample %||% 0))
    nr <- input$lab_nref %||% 200; nt <- input$lab_ntest %||% 150; rho <- input$lab_rho %||% 0.4
    Sg <- matrix(c(1, rho, rho, 1), 2); L <- chol(Sg)
    ref <- matrix(stats::rnorm(nr * 2), nr) %*% L
    tst <- (matrix(stats::rnorm(nt * 2), nt) %*% L) * (input$lab_spread %||% 1)
    tst[, 1] <- tst[, 1] + (input$lab_dx %||% 0); tst[, 2] <- tst[, 2] + (input$lab_dy %||% 0)
    p <- input$lab_p %||% 0.9
    env <- findEvn(ref[, 1], ref[, 2], p = p, expansion = input$lab_method %||% "peel")
    inside <- pip(tst[, 1], tst[, 2], env$hull)
    k <- sum(inside); ci <- wilson_ci(k, nt)
    list(ref = ref, tst = tst, env = env, inside = inside, PI = k / nt, ci = c(ci$lower, ci$upper),
         binom = stats::binom.test(k, nt, p)$p.value, p = p, ref_cov = mean(pip(ref[, 1], ref[, 2], env$hull)), nt = nt)
  })
  output$lab_plot <- renderPlotly({
    s <- lab_sim(); h <- as.data.frame(s$env$hull); names(h) <- c("x", "y")
    plot_ly() %>%
      add_trace(x = s$ref[, 1], y = s$ref[, 2], type = "scatter", mode = "markers", name = "Reference", marker = list(color = "rgba(0,194,255,.45)", size = 6)) %>%
      add_trace(data = h, x = ~x, y = ~y, type = "scatter", mode = "lines", fill = "toself", fillcolor = "rgba(46,230,166,.08)", line = list(color = COL_IN, width = 2.5), name = "Envelope") %>%
      add_trace(x = s$tst[s$inside, 1], y = s$tst[s$inside, 2], type = "scatter", mode = "markers", name = "Test inside", marker = list(color = COL_IN, size = 8, line = list(color = "#03121e", width = .6))) %>%
      add_trace(x = s$tst[!s$inside, 1], y = s$tst[!s$inside, 2], type = "scatter", mode = "markers", name = "Test outside", marker = list(color = COL_OUT, size = 9, symbol = "diamond", line = list(color = "#fff", width = .6))) %>%
      pl_layout(xlab = "Parameter 1 (log scale, standardised)", ylab = "Parameter 2 (log scale, standardised)", xaxis = list(range = c(-5, 5)), yaxis = list(range = c(-5, 5)))
  })
  output$lab_kpis <- renderUI({
    s <- lab_sim()
    div(class = "kpi-row",
        kpi("Simulated PI", fmt(s$PI, 3), sprintf("95%% CI %s-%s", fmt(s$ci[1], 3), fmt(s$ci[2], 3)), PI_STATUS_COLOURS[[pi_status(s$PI)]]),
        kpi("Binomial test vs p", fmt_p(s$binom), if (s$binom < 0.05) "change detected" else "no change detected"),
        kpi("Reference coverage", sprintf("%.0f%%", 100 * s$ref_cov), sprintf("target p = %.0f%%", 100 * s$p)),
        kpi("Detectable PI", fmt(pi_min_detectable(s$nt, s$p), 3), sprintf("with n = %d at 80%% power", s$nt)))
  })
  output$lab_explain <- renderUI({
    s <- lab_sim(); dx <- input$lab_dx %||% 0; dy <- input$lab_dy %||% 0; sp <- input$lab_spread %||% 1
    explain_box(
      if (dx == 0 && dy == 0 && sp == 1) "Test and Reference are drawn from the <b>same</b> distribution. With hull peeling the PI should fluctuate around p, and the binomial test should rarely (about 5% of the time) report a change. Press <b>New random sample</b> repeatedly to see this sampling variability. "
      else sprintf("The Test community is shifted by (%+.1f, %+.1f) standard deviations and its spread is x%.1f. ", dx, dy, sp),
      sprintf("Here the PI is %.3f. ", s$PI),
      "Try: (1) a small shift with n = 30 versus n = 500 - power matters; (2) spread &gt; 1 without a shift - a more variable community also lowers the PI; ",
      "(3) switch the construction to <i>Convex hull</i> - reference coverage jumps to 100% and PI = p no longer means 'no change'.", title = "What to notice")
  })

  # ---------------------------------------------------------- Learning Lab: EQR concepts
  output$lab_eqr_plot <- renderPlotly({
    rr <- seq(0, 3, length.out = 301); md <- input$lab_maxdev %||% 1; sdl <- input$lab_refsd %||% 0.5
    set.seed(5); refv <- exp(stats::rnorm(400, 0, sdl)); rc <- stats::median(refv)
    std <- pmin(rr, 1); std_unc <- rr
    bi_rel <- eqr_values(rr * rc, refv, rc, "bidirectional", list(bidir_method = "relative", max_dev = md))
    bi_pct <- eqr_values(rr * rc, refv, rc, "bidirectional", list(bidir_method = "percentile"))
    bands <- lapply(list(c(0, .2, "Bad"), c(.2, .4, "Poor"), c(.4, .6, "Moderate"), c(.6, .8, "Good"), c(.8, 1.05, "High")), function(b)
      list(type = "rect", layer = "below", x0 = 0, x1 = 1, xref = "paper", y0 = as.numeric(b[1]), y1 = as.numeric(b[2]), line = list(width = 0),
           fillcolor = grDevices::adjustcolor(EQR_CLASS_COLOURS[[b[3]]], 0.12)))
    plot_ly(x = rr) %>%
      add_trace(y = std, type = "scatter", mode = "lines", name = "Standard (capped at 1)", line = list(color = "#4cc9f0", width = 3)) %>%
      add_trace(y = std_unc, type = "scatter", mode = "lines", name = "Standard (uncapped)", line = list(color = "#4cc9f0", width = 1.5, dash = "dot")) %>%
      add_trace(y = bi_rel, type = "scatter", mode = "lines", name = "Bi-directional (relative)", line = list(color = "#ffd166", width = 3)) %>%
      add_trace(y = bi_pct, type = "scatter", mode = "lines", name = "Bi-directional (percentile)", line = list(color = COL_TEST, width = 3)) %>%
      pl_layout(xlab = "Observed / reference value", ylab = "EQR", yaxis = list(range = c(0, 1.6)), shapes = c(bands,
                list(list(type = "line", x0 = 1, x1 = 1, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#fff", dash = "dash")))))
  })
  output$lab_eqr_explain <- renderUI({
    explain_box("The dashed vertical line marks a Test value equal to the reference. ",
      "<b>Standard EQR</b> (blue) keeps rising with the observed value: correct for diversity, where more is better, but it would wrongly reward a bloom or an invasive species. ",
      "<b>Bi-directional EQR</b> peaks at the reference value and falls on both sides: an increase and a decrease are both departures from good status. ",
      "The <i>relative</i> version falls linearly and reaches 0 at the chosen deviation; the <i>percentile</i> version follows the natural variability of the reference - a wider reference distribution (larger SD) tolerates larger departures.",
      title = "Two EQR concepts")
  })

  # ---------------------------------------------------------- Learning Lab: trends & autocorrelation
  lab_ts <- reactive({
    input$lab_ts_resample
    set.seed(10 + (input$lab_ts_resample %||% 0)); n <- input$lab_ts_n %||% 25; phi <- input$lab_phi %||% 0.6; b <- input$lab_trend %||% 0
    e <- as.numeric(stats::arima.sim(list(ar = if (phi > 0) phi else NULL), n = n, sd = 1)); yr <- 2000 + seq_len(n)
    y <- b * seq_len(n) + e
    list(y = y, yr = yr, mk = mann_kendall(y, yr), phi = phi, b = b)
  })
  output$lab_ts_plot <- renderPlotly({
    s <- lab_ts(); mk <- s$mk
    plot_ly(x = s$yr, y = s$y, type = "scatter", mode = "lines+markers", name = "Series", line = list(color = COL_REF, width = 2.5)) %>%
      add_trace(x = s$yr, y = mk$intercept + mk$sen * s$yr, type = "scatter", mode = "lines", name = "Sen trend", line = list(color = "#ffd166", dash = "dash", width = 2.5)) %>%
      pl_layout(xlab = "Year", ylab = "Value")
  })
  output$lab_ts_explain <- renderUI({
    s <- lab_ts(); mk <- s$mk
    tagList(div(class = "kpi-row",
                kpi("Classical MK p", fmt_p(mk$p_raw %||% mk$p), if (is.finite(mk$p_raw %||% mk$p) && (mk$p_raw %||% mk$p) < 0.05) "trend declared" else "no trend"),
                kpi("Autocorrelation-corrected p", fmt_p(mk$p), sprintf("variance inflated x%.2f", mk$autocorr_factor %||% 1)),
                kpi("True trend", s$b, "per time step")),
            explain_box("Set the true trend to 0 and increase autocorrelation (phi): the classical test often 'finds' trends that are not there, because neighbouring years are not independent. ",
                        "The Hamed-Rao correction used throughout this app inflates the variance accordingly and keeps false alarms near 5%. Press <b>New series</b> several times to see the difference.",
                        title = "Why the correction matters"))
  })
}

#############################################################################
#  SERVER - EQR (Standard OR Bi-directional, never both) + RATIO BUILDER
#############################################################################
server_eqr <- function(input, output, session, rv, S) {

  need_eqr <- function() validate(need(!is.null(rv$eqr$assess), "Press 'Compute selected EQR' (or Run analysis) to calculate the EQR."))

  # ---------------------------------------------------------- choices
  observe({
    v <- tryCatch(S$common_numeric(), error = function(e) character(0)); if (!length(v)) return()
    taxa <- guess_taxa_vars(v); if (!length(taxa)) taxa <- v
    cur <- isolate(input$eqr_taxa)
    updateSelectizeInput(session, "eqr_taxa", choices = v, selected = if (length(intersect(cur, v))) intersect(cur, v) else taxa)
    updateSelectInput(session, "eqr_single", choices = v, selected = keep_sel(isolate(input$eqr_single), v))
    for (id in c("rb_num", "rb_den")) updateSelectizeInput(session, id, choices = v, selected = intersect(isolate(input[[id]]), v))
  })

  # ---------------------------------------------------------- recommendation
  output$eqr_recommend <- renderUI({
    rec <- eqr_recommendation(input$eqr_metric %||% "shannon"); chosen <- input$eqr_mode %||% "standard"
    mismatch <- rec$mode != chosen
    div(style = "margin-top:.5rem;",
        div(class = paste("mode-banner", if (mismatch) "mode-warn" else if (chosen == "standard") "mode-std" else "mode-bi"),
            icon(if (mismatch) "triangle-exclamation" else "circle-check"), " ", rec$text,
            if (mismatch) tags$b(" You have selected the other concept - this is allowed, but justify it in the report.")))
  })

  eqr_spec <- reactive({
    m <- input$eqr_metric %||% "shannon"
    list(metric = m, taxa = input$eqr_taxa, single = input$eqr_single,
         num = rv$ratio_spec$num %||% input$rb_num, den = rv$ratio_spec$den %||% input$rb_den,
         ratio_transform = rv$ratio_spec$transform %||% input$rb_transform %||% "none",
         pseudo = rv$ratio_spec$pseudo %||% input$rb_pseudo %||% 1)
  })
  metric_label <- reactive({
    s <- eqr_spec()
    if (s$metric == "ratio") sprintf("Ratio (%s) / (%s)%s", paste(s$num, collapse = "+"), paste(s$den, collapse = "+"),
                                     switch(s$ratio_transform, log10 = ", log10", proportion = ", as proportion A/(A+B)", ""))
    else if (s$metric == "single") s$single else names(EQR_METRICS)[EQR_METRICS == s$metric]
  })

  # ---------------------------------------------------------- compute
  compute_eqr <- function(silent = FALSE) {
    if (is.null(rv$ref) || is.null(rv$test)) { if (!silent) showNotification("Load Reference and Test data first.", type = "warning"); return(invisible(FALSE)) }
    spec <- eqr_spec(); mode <- input$eqr_mode %||% "standard"
    if (spec$metric == "ratio" && (!length(spec$num) || !length(spec$den))) {
      if (!silent) showNotification("Define groups A and B in the Ratio Builder first.", type = "warning"); return(invisible(FALSE))
    }
    if (spec$metric %in% c("shannon", "simpson", "evenness", "richness", "total_abund") && length(spec$taxa) < (if (spec$metric == "total_abund") 1 else 2)) {
      if (!silent) showNotification("Select the taxa / groups to use for this metric.", type = "warning"); return(invisible(FALSE))
    }
    ref_sel <- S$ref_period_data(); test <- fill_station(rv$test)
    rvals <- compute_metric(ref_sel, spec); tvals <- compute_metric(test, spec)
    opts <- list(cap = isTRUE(input$eqr_cap), bidir_method = input$bidir_method %||% "relative", max_dev = input$bidir_maxdev %||% 1)
    bounds <- c(input$eqr_b1, input$eqr_b2, input$eqr_b3, input$eqr_b4); bounds[!is.finite(bounds)] <- c(.8, .6, .4, .2)[!is.finite(bounds)]
    stat <- input$eqr_ref_stat %||% "median"; B <- max(100, input$eqr_boot %||% 1000)
    a <- withProgress(message = sprintf("Computing %s EQR", if (mode == "standard") "standard" else "bi-directional"), value = 0.2,
                      eqr_assess(rvals, tvals, mode, opts, B, bounds, stat))
    if (is.null(a)) { showNotification("EQR: not enough finite indicator values (need >= 3 reference values).", type = "error"); return(invisible(FALSE)) }
    if (!is.null(a$error)) { showNotification(a$error, type = "error", duration = 10); rv$eqr <- NULL; return(invisible(FALSE)) }
    rf <- rvals[is.finite(rvals)]
    samp <- data.frame(.row_id = test$.row_id, Station = test$Station,
                       Year = if ("Year" %in% names(test)) test$Year else NA, Month = if ("Month" %in% names(test)) test$Month else NA,
                       latitude = if (!is.null(find_context_column(test, "latitude"))) suppressWarnings(as.numeric(test[[find_context_column(test, "latitude")]])) else NA_real_,
                       longitude = if (!is.null(find_context_column(test, "longitude"))) suppressWarnings(as.numeric(test[[find_context_column(test, "longitude")]])) else NA_real_,
                       value = tvals)
    samp$EQR <- ifelse(is.finite(samp$value), eqr_values(samp$value, rf, a$ref_centre, mode, opts), NA_real_)
    samp$Class <- eqr_class(samp$EQR, bounds)
    min_n <- input$eqr_min_n %||% 3
    st <- eqr_grouped(samp, "value", "Station", rf, mode, opts, bounds, stat, B = min(300, B), min_n = min_n)
    yr <- if (any(is.finite(samp$Year))) eqr_grouped(samp, "value", "Year", rf, mode, opts, bounds, stat, B = min(300, B), min_n = min_n) else NULL
    ngrp <- length(unique(paste(samp$Station, samp$Year)))
    sy <- if (any(is.finite(samp$Year))) eqr_grouped(samp, "value", c("Station", "Year"), rf, mode, opts, bounds, stat, B = if (ngrp > 300) 50 else 100, min_n = 1) else NULL
    ref_samp <- data.frame(Year = if ("Year" %in% names(ref_sel)) ref_sel$Year else NA, value = rvals)
    rv$eqr <- list(assess = a, samples = samp, station = st, annual = yr, station_year = sy, ref_samples = ref_samp,
                   spec = spec, label = metric_label(), mode = mode, opts = opts, bounds = bounds, stat = stat, time = Sys.time(),
                   ref_label = S$ref_period_label())
    if (!silent) showNotification(sprintf("%s EQR = %.3f (%s, %.0f%% class confidence).", if (mode == "standard") "Standard" else "Bi-directional",
                                          a$eqr, a$class, 100 * a$confidence), type = "message")
    invisible(TRUE)
  }
  S$compute_eqr <- compute_eqr
  observeEvent(input$compute_eqr, compute_eqr())
  # switching concept recomputes ONLY the newly selected EQR (if one had been computed)
  observeEvent(input$eqr_mode, { if (!is.null(rv$eqr)) compute_eqr() }, ignoreInit = TRUE)
  output$eqr_status_text <- renderText({
    if (is.null(rv$eqr)) return("No EQR computed yet.")
    stale <- !identical(rv$eqr$mode, input$eqr_mode) || !identical(rv$eqr$spec$metric, input$eqr_metric)
    paste0("Showing ", if (rv$eqr$mode == "standard") "Standard" else "Bi-directional", " EQR of ", rv$eqr$label, " (", format(rv$eqr$time, "%H:%M:%S"), ")",
           if (stale) " - settings changed, press Compute to update." else "")
  })

  # ---------------------------------------------------------- ratio builder
  rb_vals <- reactive({
    req(rv$ref, rv$test, length(input$rb_num), length(input$rb_den))
    spec <- list(metric = "ratio", num = input$rb_num, den = input$rb_den, ratio_transform = input$rb_transform, pseudo = input$rb_pseudo %||% 1)
    rs <- S$ref_period_data()
    list(ref = data.frame(Dataset = "Reference", Year = if ("Year" %in% names(rs)) rs$Year else NA_real_, v = compute_metric(rs, spec)),
         test = data.frame(Dataset = "Test", Year = if ("Year" %in% names(rv$test)) rv$test$Year else NA_real_, v = compute_metric(rv$test, spec)), spec = spec)
  })
  output$ratio_summary_inline <- renderUI({
    if (!length(rv$ratio_spec$num)) return(span(class = "status-pill status-no", "Define A and B in the Ratio Builder tab"))
    span(class = "status-pill status-ok", sprintf("(%s) / (%s)", paste(rv$ratio_spec$num, collapse = "+"), paste(rv$ratio_spec$den, collapse = "+")))
  })
  observeEvent(input$rb_use, {
    req(length(input$rb_num), length(input$rb_den))
    if (length(intersect(input$rb_num, input$rb_den))) { showNotification("A variable cannot be in both groups.", type = "error"); return() }
    rv$ratio_spec <- list(num = input$rb_num, den = input$rb_den, transform = input$rb_transform, pseudo = input$rb_pseudo %||% 1)
    updateSelectInput(session, "eqr_metric", selected = "ratio")
    rec <- eqr_recommendation("ratio"); updateRadioButtons(session, "eqr_mode", selected = rec$mode)
    showNotification("Ratio set as the EQR metric (Bi-directional EQR pre-selected as recommended). Press 'Compute selected EQR'.", type = "message", duration = 6)
  })
  observeEvent(input$rb_add, {
    req(length(input$rb_num), length(input$rb_den))
    nm <- make.names(input$rb_name %||% "Ratio_A_B")
    spec <- list(metric = "ratio", num = input$rb_num, den = input$rb_den, ratio_transform = input$rb_transform, pseudo = input$rb_pseudo %||% 1)
    rv$ref[[nm]] <- compute_metric(rv$ref, spec); rv$test[[nm]] <- compute_metric(rv$test, spec)
    rv$ql_log <- c(rv$ql_log, sprintf("%s ratio column '%s' = (%s)/(%s) added to both datasets", format(Sys.time(), "%H:%M:%S"), nm,
                                      paste(input$rb_num, collapse = "+"), paste(input$rb_den, collapse = "+")))
    showNotification(sprintf("Column '%s' added - it is now available as a PI parameter and in all analyses.", nm), type = "message")
  })
  output$rb_plot <- renderPlotly({
    if (!length(input$rb_num) || !length(input$rb_den)) return(empty_plot("Choose the variables for groups A and B."))
    r <- rb_vals(); d <- rbind(r$ref[, c("Dataset", "v")], r$test[, c("Dataset", "v")]); d <- d[is.finite(d$v), ]
    lg <- r$spec$ratio_transform == "none" && use_log(d$v)
    d$y <- if (lg) log10(d$v) else d$v
    p <- plot_ly()
    for (g in unique(d$Dataset)) {
      dg <- d[d$Dataset == g, ]; col <- if (g == "Reference") COL_REF else COL_TEST
      p <- p %>% add_trace(data = dg, x = ~Dataset, y = ~y, type = "violin", name = g, box = list(visible = TRUE), meanline = list(visible = TRUE),
                           points = FALSE, line = list(color = col), fillcolor = grDevices::adjustcolor(col, 0.35))
    }
    p %>% pl_layout(xlab = NULL, ylab = if (lg) "Ratio (log scale)" else "Ratio", yaxis = if (lg) log_ticks(range(d$y)) else list())
  })
  output$rb_plot_explain <- renderUI({
    req(length(input$rb_num), length(input$rb_den)); r <- rb_vals()
    a <- r$ref$v[is.finite(r$ref$v)]; b <- r$test$v[is.finite(r$test$v)]; req(length(a) > 2, length(b) > 2)
    cd <- cliffs_delta(b, a)
    explain_box(sprintf("Median ratio: <b>%s</b> in the reference period vs <b>%s</b> in the Test data (%+.0f%%; Cliff's delta %.2f, %s effect). ",
                        signif(stats::median(a), 4), signif(stats::median(b), 4), 100 * (stats::median(b) - stats::median(a)) / abs(stats::median(a)), cd, tolower(effect_label(cd))),
      "Ratios between functional groups (e.g. diatoms / dinoflagellates, large / small copepods, carnivores / herbivores) are sensitive to changes in food-web structure; ",
      "because both an increase and a decrease can signal disturbance, the <b>Bi-directional EQR</b> is recommended for ratios.")
  })
  output$rb_time <- renderPlotly({
    if (!length(input$rb_num) || !length(input$rb_den)) return(empty_plot())
    r <- rb_vals(); d <- rbind(r$ref, r$test); d <- d[is.finite(d$v) & is.finite(d$Year), ]
    if (!nrow(d)) return(empty_plot("Needs a Year column."))
    a <- d %>% dplyr::group_by(Dataset, Year) %>% dplyr::summarise(m = stats::median(v), q1 = stats::quantile(v, .25), q3 = stats::quantile(v, .75), .groups = "drop")
    plot_ly(a, x = ~Year, y = ~m, color = ~Dataset, colors = c(COL_REF, COL_TEST), type = "scatter", mode = "lines+markers",
            error_y = list(type = "data", symmetric = FALSE, array = ~q3 - m, arrayminus = ~m - q1, thickness = 1)) %>%
      pl_layout(xlab = "Year", ylab = "Median ratio")
  })

  # ---------------------------------------------------------- summary
  output$eqr_kpis <- renderUI({
    need_eqr(); a <- rv$eqr$assess; col <- EQR_CLASS_COLOURS[[a$class]]
    div(class = "kpi-row",
        kpi(if (a$mode == "standard") "Standard EQR" else "Bi-directional EQR", fmt(a$eqr, 3), sprintf("95%% CI %s - %s", fmt(a$ci[1], 3), fmt(a$ci[2], 3)), col),
        kpi("Status class", a$class, sprintf("%.0f%% of bootstrap draws in this class", 100 * a$confidence), col),
        kpi("Deviation from reference", sprintf("%+.1f%%", a$deviation_pct), a$direction),
        kpi("Indicator", signif(a$test_centre, 4), sprintf("Test %s vs reference %s", rv$eqr$stat, signif(a$ref_centre, 4))),
        kpi("Samples", sprintf("%d / %d", a$n_test, a$n_ref), "Test / Reference"))
  })
  output$eqr_gauge <- renderPlotly({
    need_eqr(); a <- rv$eqr$assess; b <- sort(rv$eqr$bounds)
    plot_ly(type = "indicator", mode = "gauge+number", value = a$eqr, number = list(valueformat = ".3f", font = list(size = 44, color = "#e3eefb")),
            gauge = list(axis = list(range = c(0, 1)), bar = list(color = "#e3eefb", thickness = 0.22), bgcolor = "rgba(0,0,0,0)", borderwidth = 0,
                         steps = list(list(range = c(0, b[1]), color = EQR_CLASS_COLOURS[["Bad"]]), list(range = c(b[1], b[2]), color = EQR_CLASS_COLOURS[["Poor"]]),
                                      list(range = c(b[2], b[3]), color = EQR_CLASS_COLOURS[["Moderate"]]), list(range = c(b[3], b[4]), color = EQR_CLASS_COLOURS[["Good"]]),
                                      list(range = c(b[4], 1), color = EQR_CLASS_COLOURS[["High"]])),
                         threshold = list(line = list(color = "#ffffff", width = 3), thickness = 0.9, value = a$ci[1]))) %>%
      layout(paper_bgcolor = "rgba(0,0,0,0)", font = PL_FONT, margin = list(t = 30, b = 10, l = 30, r = 30),
             annotations = list(list(text = sprintf("95%% CI %.3f-%.3f", a$ci[1], a$ci[2]), x = 0.5, y = 0.02, xref = "paper", yref = "paper",
                                     showarrow = FALSE, font = list(color = "#a9c6df")))) %>% config(displaylogo = FALSE)
  })
  output$eqr_summary_explain <- renderUI({
    need_eqr(); e <- rv$eqr; a <- e$assess
    how <- if (a$mode == "standard") sprintf("<b>Standard EQR</b> = Test %s / Reference %s = %s / %s%s. Values below 1 mean the indicator is lower than under reference conditions; higher values are better.",
                                             e$stat, e$stat, signif(a$test_centre, 4), signif(a$ref_centre, 4), if (isTRUE(e$opts$cap)) " (capped at 1)" else "")
           else if (e$opts$bidir_method == "percentile") "<b>Bi-directional EQR</b> (distribution-based) = 1 - |2F - 1|, where F is the position of the Test value in the reference distribution: 1 at the reference median, falling to 0 at either extreme - so both increases and decreases are penalised equally."
           else sprintf("<b>Bi-directional EQR</b> = 1 - min(|Test - Reference| / Reference / %s, 1): any departure, upwards or downwards, reduces the EQR; a deviation of %s x the reference value gives EQR = 0.", e$opts$max_dev, e$opts$max_dev)
    explain_box(sprintf("Indicator: <b>%s</b>; reference period %s. ", e$label, e$ref_label), how, "<br/><br/>",
      sprintf("Result: EQR = <b>%.3f</b> (95%% CI %.3f-%.3f) -> <b>%s</b> status. ", a$eqr, a$ci[1], a$ci[2], a$class),
      sprintf("The class is assigned with <b>%.0f%% confidence</b> (share of bootstrap draws falling in that class)%s. ", 100 * a$confidence,
              if (a$confidence < 0.75) " - <b>the classification is uncertain</b>; consider more samples or report the class probabilities" else ""),
      sprintf("The Test %s is %s (%+.1f%%; Mann-Whitney p %s).", e$stat, tolower(a$direction), a$deviation_pct, fmt_p(a$mann_whitney_p)))
  })

  # ---------------------------------------------------------- uncertainty
  class_bands <- function(bounds, axis = "x") {
    b <- sort(c(0, bounds, 1.5)); nm <- c("Bad", "Poor", "Moderate", "Good", "High")
    lapply(1:5, function(i) {
      s <- list(type = "rect", layer = "below", line = list(width = 0), fillcolor = grDevices::adjustcolor(EQR_CLASS_COLOURS[[nm[i]]], 0.13))
      if (axis == "x") c(s, list(x0 = b[i], x1 = b[i + 1], y0 = 0, y1 = 1, yref = "paper")) else c(s, list(y0 = b[i], y1 = b[i + 1], x0 = 0, x1 = 1, xref = "paper"))
    })
  }
  output$eqr_boot_plot <- renderPlotly({
    need_eqr(); a <- rv$eqr$assess
    sh <- c(class_bands(rv$eqr$bounds, "x"),
            lapply(a$ci, function(v) list(type = "line", x0 = v, x1 = v, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#fff", dash = "dash"))),
            list(list(type = "line", x0 = a$eqr, x1 = a$eqr, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#ffd166", width = 3))))
    plot_ly(x = a$boot, type = "histogram", nbinsx = 60, marker = list(color = "rgba(0,194,255,0.75)", line = list(color = "#06121e", width = 0.5)),
            hovertemplate = "EQR %{x}<br>%{y} draws<extra></extra>") %>%
      pl_layout(xlab = "EQR", ylab = "Bootstrap draws", shapes = sh, xaxis = list(range = c(max(0, min(a$boot) - 0.05), min(1.2, max(a$boot) + 0.05))))
  })
  output$eqr_boot_plot_explain <- renderUI({
    need_eqr(); a <- rv$eqr$assess
    explain_box(sprintf("%d bootstrap replicates resample Reference and Test samples independently and recompute the EQR. The 95%% interval is %.3f-%.3f (80%% interval %.3f-%.3f). ",
                        length(a$boot), a$ci[1], a$ci[2], a$ci80[1], a$ci80[2]),
                "Background colours are the status classes; when the interval crosses a class boundary, the class assignment is uncertain and should be reported with its probability (right).")
  })
  output$eqr_class_prob <- renderPlotly({
    need_eqr(); pr <- rv$eqr$assess$class_probs; d <- data.frame(Class = factor(names(pr), levels = rev(names(EQR_CLASS_COLOURS))), P = unname(pr))
    plot_ly(d, x = ~P, y = ~Class, type = "bar", orientation = "h", marker = list(color = unname(EQR_CLASS_COLOURS[as.character(d$Class)])),
            text = ~sprintf("%.0f%%", 100 * P), textposition = "outside", hovertemplate = "%{y}: %{x:.1%}<extra></extra>") %>%
      pl_layout(xlab = "Probability", ylab = NULL, xaxis = list(range = c(0, 1.15), tickformat = ".0%"))
  })
  output$eqr_persample <- renderPlotly({
    need_eqr(); s <- rv$eqr$samples; s <- s[is.finite(s$EQR), ]
    plot_ly(s, x = ~EQR, type = "histogram", nbinsx = 40, marker = list(color = "rgba(46,230,166,0.7)")) %>%
      pl_layout(xlab = "Per-sample EQR", ylab = "Samples", shapes = class_bands(rv$eqr$bounds, "x"))
  })
  output$eqr_persample_explain <- renderUI({
    need_eqr(); s <- rv$eqr$samples; s <- s[is.finite(s$EQR), ]; tb <- prop.table(table(factor(s$Class, levels = names(EQR_CLASS_COLOURS))))
    explain_box("Each Test sample is compared with the reference value individually. ",
                paste(sprintf("%s: %.0f%%", names(tb), 100 * tb), collapse = " | "), ". ",
                "A wide spread means the overall class hides substantial within-period variability (e.g. seasonal bloom events).")
  })

  # ---------------------------------------------------------- comparative
  output$eqr_compare_dist <- renderPlotly({
    need_eqr(); a <- rv$eqr$assess
    d <- rbind(data.frame(Dataset = "Reference", v = a$ref_vals), data.frame(Dataset = "Test", v = a$test_vals))
    plot_ly(d, x = ~Dataset, y = ~v, color = ~Dataset, colors = c(COL_REF, COL_TEST), type = "violin", box = list(visible = TRUE),
            meanline = list(visible = TRUE), points = FALSE) %>% pl_layout(xlab = NULL, ylab = rv$eqr$label)
  })
  compare_tab <- reactive({
    need_eqr(); a <- rv$eqr$assess; set.seed(4)
    tb <- stats::quantile(replicate(1000, centre_stat(sample(a$test_vals, replace = TRUE), rv$eqr$stat)), c(.025, .975), names = FALSE)
    rb <- stats::quantile(replicate(1000, centre_stat(sample(a$ref_vals, replace = TRUE), rv$eqr$stat)), c(.025, .975), names = FALSE)
    data.frame(Quantity = c(paste("Reference", rv$eqr$stat), paste("Test", rv$eqr$stat), "EQR"),
               Value = c(a$ref_centre, a$test_centre, a$eqr), Lower = c(rb[1], tb[1], a$ci[1]), Upper = c(rb[2], tb[2], a$ci[2]),
               n = c(a$n_ref, a$n_test, NA), stringsAsFactors = FALSE)
  })
  output$eqr_compare_bar <- renderPlotly({
    ct <- compare_tab()[1:2, ]
    # All values passed to plotly are plain unnamed numerics / strings; this is what removes the "[object Object]" labels of v3.
    plot_ly(x = ct$Quantity, y = unname(ct$Value), type = "bar", marker = list(color = c(COL_REF, COL_TEST), line = list(color = "#fff", width = 1)),
            error_y = list(type = "data", symmetric = FALSE, array = unname(ct$Upper - ct$Value), arrayminus = unname(ct$Value - ct$Lower), color = "#e3eefb", thickness = 2, width = 10),
            text = sprintf("%.4g [%.4g-%.4g]", ct$Value, ct$Lower, ct$Upper), textposition = "outside", hoverinfo = "text") %>%
      pl_layout(xlab = NULL, ylab = rv$eqr$label)
  })
  output$eqr_compare_bar_explain <- renderUI({
    ct <- compare_tab(); a <- rv$eqr$assess
    overlap <- !(ct$Upper[1] < ct$Lower[2] || ct$Upper[2] < ct$Lower[1])
    explain_box(sprintf("Reference %s %s [%s-%s] vs Test %s [%s-%s]. ", rv$eqr$stat, signif(ct$Value[1], 4), signif(ct$Lower[1], 4), signif(ct$Upper[1], 4),
                        signif(ct$Value[2], 4), signif(ct$Lower[2], 4), signif(ct$Upper[2], 4)),
                if (overlap) "The confidence intervals overlap, so the difference in central value is not clear-cut." else "<b>The confidence intervals do not overlap</b> - the shift in the indicator is robust.",
                " Bars compare the indicator itself (not the EQR), so reference and test are on the same, interpretable scale.")
  })
  output$eqr_compare_tbl <- renderDT(dt_table(compare_tab(), page = 5))

  # ---------------------------------------------------------- station
  output$eqr_station_forest <- renderPlotly({
    need_eqr(); s <- rv$eqr$station; if (is.null(s) || !nrow(s)) return(empty_plot(sprintf("No station with at least %d samples.", input$eqr_min_n %||% 3)))
    s <- s[order(s$EQR), ]; s$Station <- factor(s$Station, levels = s$Station)
    plot_ly(s, y = ~Station, x = ~EQR, type = "scatter", mode = "markers",
            error_x = list(type = "data", symmetric = FALSE, array = ~EQR_upper - EQR, arrayminus = ~EQR - EQR_lower, color = "#8fb3d1", thickness = 1.5, width = 4),
            marker = list(size = ~8 + 10 * Confidence, color = unname(EQR_CLASS_COLOURS[s$Class]), line = list(color = "#fff", width = 1)),
            text = ~sprintf("<b>%s</b><br>EQR %.3f [%.3f-%.3f]<br>%s (%.0f%% confidence)<br>n = %d", Station, EQR, EQR_lower, EQR_upper, Class, 100 * Confidence, n),
            hoverinfo = "text") %>%
      pl_layout(xlab = "EQR", ylab = NULL, shapes = class_bands(rv$eqr$bounds, "x"), xaxis = list(range = c(0, max(1.05, max(s$EQR_upper, na.rm = TRUE)))))
  })
  output$eqr_station_forest_explain <- renderUI({
    need_eqr(); s <- rv$eqr$station; req(s, nrow(s))
    tb <- table(factor(s$Class, levels = names(EQR_CLASS_COLOURS)))
    unc <- s$Station[s$Confidence < 0.6]
    explain_box(sprintf("%d stations assessed: ", nrow(s)), paste(sprintf("%s %d", names(tb), tb), collapse = ", "), ". ",
                sprintf("Lowest EQR at <b>%s</b> (%.3f); highest at <b>%s</b> (%.3f). ", s$Station[which.min(s$EQR)], min(s$EQR), s$Station[which.max(s$EQR)], max(s$EQR)),
                if (length(unc)) sprintf("Class assignment is uncertain (&lt; 60%% confidence) at: %s. ", paste(unc, collapse = ", ")) else "All station classes are assigned with at least 60% confidence. ",
                "Marker size reflects class confidence; bars are 95% bootstrap intervals.")
  })
  output$eqr_station_tbl <- renderDT({ need_eqr(); dt_table(rv$eqr$station, page = 12) })

  # ---------------------------------------------------------- temporal
  output$eqr_annual_plot <- renderPlotly({
    need_eqr(); d <- rv$eqr$annual; if (is.null(d) || nrow(d) < 2) return(empty_plot("Needs at least two years with enough samples."))
    d <- d[order(d$Year), ]; mk <- mann_kendall(d$EQR, d$Year); tt <- range(d$Year)
    plot_ly(d, x = ~Year) %>%
      add_ribbons(ymin = ~EQR_lower, ymax = ~EQR_upper, fillcolor = "rgba(227,238,251,0.15)", line = list(color = "transparent"), name = "95% CI", hoverinfo = "skip") %>%
      add_trace(y = ~EQR, type = "scatter", mode = "lines+markers", name = "Annual EQR", line = list(color = "#e3eefb", width = 3),
                marker = list(size = 10, color = unname(EQR_CLASS_COLOURS[d$Class]), line = list(color = "#06121e", width = 1)),
                text = ~sprintf("%d: EQR %.3f [%.3f-%.3f]<br>%s (%.0f%%), n = %d", Year, EQR, EQR_lower, EQR_upper, Class, 100 * Confidence, n), hoverinfo = "text") %>%
      add_trace(x = tt, y = mk$intercept + mk$sen * tt, type = "scatter", mode = "lines", name = "Sen trend", line = list(color = "#ffd166", dash = "dash", width = 2)) %>%
      pl_layout(xlab = "Year", ylab = "EQR", shapes = class_bands(rv$eqr$bounds, "y"), yaxis = list(range = c(0, max(1.05, max(d$EQR_upper, na.rm = TRUE)))))
  })
  output$eqr_annual_plot_explain <- renderUI({
    need_eqr(); d <- rv$eqr$annual; req(d, nrow(d) >= 3); mk <- mann_kendall(d$EQR, d$Year)
    explain_box(sprintf("Annual EQR: <b>%s</b> (Sen slope %+.4f per year, Mann-Kendall p %s). ", tolower(mk$trend), mk$sen, fmt_p(mk$p)),
                sprintf("%d of %d years are classified Good or High. ", sum(d$Class %in% c("Good", "High")), nrow(d)),
                "Ribbon = 95% bootstrap interval per year; background bands = status classes.")
  })
  output$eqr_station_year <- renderPlotly({
    need_eqr(); d <- rv$eqr$station_year; if (is.null(d) || !nrow(d)) return(empty_plot("Needs Station and Year."))
    plot_ly(d, x = ~Year, y = ~Station, z = ~EQR, type = "heatmap", zmin = 0, zmax = 1,
            colorscale = list(c(0, EQR_CLASS_COLOURS[["Bad"]]), c(0.3, EQR_CLASS_COLOURS[["Poor"]]), c(0.5, EQR_CLASS_COLOURS[["Moderate"]]),
                              c(0.7, EQR_CLASS_COLOURS[["Good"]]), c(1, EQR_CLASS_COLOURS[["High"]])),
            text = ~sprintf("%s %d: EQR %.3f (%s), n = %d", Station, Year, EQR, Class, n), hoverinfo = "text") %>% pl_layout(xlab = "Year", ylab = NULL)
  })
  output$eqr_trend_tbl <- renderDT({
    need_eqr(); out <- dplyr::bind_rows(if (!is.null(rv$eqr$annual)) cbind(Scale = "Annual (all stations)", trend_table(rv$eqr$annual, "EQR", "Year")),
                             if (!is.null(rv$eqr$station_year)) cbind(Scale = "Per station", trend_table(rv$eqr$station_year, "EQR", "Year", "Station")))
    dt_table(out, page = 8)
  })

  # ---------------------------------------------------------- management
  output$eqr_management <- renderUI({
    need_eqr(); e <- rv$eqr; a <- e$assess
    bi <- a$mode == "bidirectional"; above <- a$deviation_pct > 0
    cls_txt <- switch(a$class,
      High = "Conditions are close to the reference state. Maintain current pressures at or below present levels and continue surveillance monitoring.",
      Good = "Conditions deviate slightly from reference but meet the 'good status' objective. Keep surveillance monitoring and watch the lower confidence bound.",
      Moderate = "Status is below the 'good' objective. Investigative monitoring and a programme of measures targeting the main pressures are required.",
      Poor = "Major deviation. Prioritise pressure reduction (see Environment & Drivers) and increase monitoring frequency.",
      Bad = "Severe deviation from reference. Immediate investigation of causes and urgent measures are required.")
    dir_txt <- if (!bi) (if (above) "The indicator exceeds the reference value - favourable for a 'more is better' indicator." else "The indicator is below the reference value - an indication of biodiversity or functional loss.")
               else if (above) "Departure is <b>upwards</b> (higher than reference): typical of enrichment, bloom-forming taxa, invasive or opportunistic species, or altered food-web ratios."
               else "Departure is <b>downwards</b> (lower than reference): typical of depletion, reduced productivity, habitat loss or shifts in food-web structure."
    tagList(
      div(class = "rec-card", h5(icon("flag"), sprintf(" %s status - %s EQR", a$class, if (bi) "Bi-directional" else "Standard")),
          p(HTML(cls_txt)), p(HTML(dir_txt)),
          p(HTML(sprintf("Confidence: %.0f%% (class probabilities: %s).", 100 * a$confidence,
                         paste(sprintf("%s %.0f%%", names(a$class_probs), 100 * a$class_probs), collapse = ", "))))),
      if (!is.null(e$station) && nrow(e$station)) div(class = "rec-card", h5(icon("location-dot"), " Spatial priorities"),
        p(HTML(sprintf("Stations below the Good/Moderate boundary: <b>%s</b>.",
                       if (any(e$station$EQR < sort(e$bounds, TRUE)[2])) paste(e$station$Station[e$station$EQR < sort(e$bounds, TRUE)[2]], collapse = ", ") else "none")))),
      div(class = "rec-card", h5(icon("compass"), " Next steps"),
          tags$ul(tags$li("Cross-check with the PI result (Results agree?) in the Spatial and Report modules."),
                  tags$li("Use Environment & Drivers to identify which pressures explain the deviation."),
                  tags$li("Report the EQR with its 95% interval and class probabilities, not as a single number.")))
    )
  })
}

#############################################################################
#  SERVER - SPATIAL ANALYSIS
#############################################################################
INDEX_LABELS <- c(PI = "PI", PI_lower = "PI (lower 95% CI)", EQR = "EQR", Confidence = "EQR class confidence", n = "Samples (n)", agreement = "PI-EQR agreement")

server_spatial <- function(input, output, session, rv, S) {

  observe({
    req(rv$res)
    yrs <- sort(unique(stats::na.omit(rv$res$points$Year)))
    updateSelectInput(session, "sp_year", choices = c("All years" = "__all__", stats::setNames(yrs, yrs)), selected = keep_sel(isolate(input$sp_year), c("__all__", yrs), "__all__"))
    st <- sort(unique(rv$res$points$Station))
    updateSelectInput(session, "sp_station", choices = st, selected = keep_sel(isolate(input$sp_station), st))
  })

  sp_data <- reactive({
    req(rv$res)
    if (is.null(input$sp_year) || input$sp_year == "__all__") return(S$stations())
    y <- as.numeric(input$sp_year)
    p <- S$station_year_pi(); p <- if (!is.null(p)) p[p$Year == y, , drop = FALSE] else NULL
    e <- rv$eqr$station_year; e <- if (!is.null(e)) e[e$Year == y, , drop = FALSE] else NULL
    if (is.null(p) || !nrow(p)) return(NULL)
    p$Status <- pi_status(p$PI)
    out <- p[, c("Station", "n", "PI", "PI_lower", "PI_upper", "Status", "latitude", "longitude")]
    if (!is.null(e) && nrow(e)) out <- merge(out, e[, c("Station", "EQR", "EQR_lower", "EQR_upper", "Class", "Confidence")], all.x = TRUE)
    else { out$EQR <- NA_real_; out$EQR_lower <- NA_real_; out$EQR_upper <- NA_real_; out$Class <- NA_character_; out$Confidence <- NA_real_ }
    rp <- pmin(pmax(match(out$Status, c("Degraded", "Poor", "Moderate", "Good", "Excellent", "Pristine")) - 1, 1), 5)
    out$agreement <- 1 - abs(rp - match(out$Class, c("Bad", "Poor", "Moderate", "Good", "High"))) / 4
    out
  })

  ref_sites <- reactive({
    req(rv$ref); d <- fill_station(rv$ref)
    la <- find_context_column(d, "latitude"); lo <- find_context_column(d, "longitude"); if (is.null(la) || is.null(lo)) return(NULL)
    d <- data.frame(Station = d$Station, lat = suppressWarnings(as.numeric(d[[la]])), lon = suppressWarnings(as.numeric(d[[lo]])))
    d <- d[is.finite(d$lat) & is.finite(d$lon), ]; if (!nrow(d)) return(NULL)
    stats::aggregate(cbind(lat, lon) ~ Station, d, mean)
  })

  popup_html <- function(d) {
    sprintf("<div style='font-family:Inter;min-width:190px'><b style='font-size:14px'>%s</b><br/>PI <b>%s</b> [%s-%s] %s<br/>EQR <b>%s</b> [%s-%s] %s%s<br/>Samples: %s<br/><span style='color:#888'>%.4f N, %.4f E</span></div>",
            d$Station, fmt(d$PI, 3), fmt(d$PI_lower, 3), fmt(d$PI_upper, 3), ifelse(is.na(d$Status), "", paste0("(", d$Status, ")")),
            fmt(d$EQR, 3), fmt(d$EQR_lower, 3), fmt(d$EQR_upper, 3), ifelse(is.na(d$Class), "", paste0("(", d$Class, ")")),
            ifelse(is.finite(d$Confidence), sprintf(", %.0f%% conf.", 100 * d$Confidence), ""), d$n, d$latitude, d$longitude)
  }

  output$sp_map <- renderLeaflet({
    d <- sp_data()
    validate(need(!is.null(d) && nrow(d), "Run the analysis with Test data containing coordinates to see the map."))
    d <- d[is.finite(d$latitude) & is.finite(d$longitude), , drop = FALSE]
    validate(need(nrow(d) > 0, "The Test data have no usable latitude / longitude."))
    idx <- input$sp_index %||% "PI"; val <- d[[idx]]
    if (all(!is.finite(val))) { idx <- "PI"; val <- d$PI }
    unit_scale <- idx %in% c("PI", "PI_lower", "EQR", "Confidence", "agreement")
    dom <- if (unit_scale) c(0, 1) else range(val, finite = TRUE)
    pal <- colorNumeric(viridis_like(input$sp_palette %||% "viridis", 11), domain = dom, na.color = "#5b6b7a")
    rng <- input$sp_size %||% c(7, 22); op <- input$sp_opacity %||% 0.85
    lbl <- d$Station; show_lab <- isTRUE(input$sp_labels)
    lab_opt <- labelOptions(noHide = show_lab, direction = "top", textsize = paste0(input$sp_label_size %||% 12, "px"),
                            className = "st-label", offset = c(0, -6), opacity = 0.95)
    m <- leaflet(options = leafletOptions(preferCanvas = TRUE, zoomControl = TRUE)) %>% addProviderTiles(input$sp_basemap %||% "CartoDB.DarkMatter")
    z <- isolate(input$sp_map_zoom); ctr <- isolate(input$sp_map_center)
    m <- if (!is.null(z) && !is.null(ctr)) setView(m, ctr$lng, ctr$lat, z) else
      fitBounds(m, min(d$longitude) - 0.15, min(d$latitude) - 0.1, max(d$longitude) + 0.15, max(d$latitude) + 0.1)
    disp <- input$sp_display %||% "points"
    add_points <- function(m, radius, cluster = FALSE) {
      addCircleMarkers(m, lng = d$longitude, lat = d$latitude, radius = radius, fillColor = pal(val), color = "#ffffff", weight = 1.2,
                       fillOpacity = op, opacity = 0.9, popup = popup_html(d), label = lbl, labelOptions = lab_opt,
                       clusterOptions = if (cluster) markerClusterOptions(showCoverageOnHover = FALSE) else NULL, group = "Stations")
    }
    add_labels_only <- function(m) if (show_lab) addLabelOnlyMarkers(m, lng = d$longitude, lat = d$latitude, label = lbl, labelOptions = lab_opt) else m
    add_surface <- function(m) {
      g <- idw_grid(d$latitude, d$longitude, val, n = input$sp_idw_res %||% 60, power = input$sp_idw_power %||% 2)
      if (is.null(g)) return(m)
      gg <- g$grid
      addRectangles(m, lng1 = gg$lon - g$dx / 2, lat1 = gg$lat - g$dy / 2, lng2 = gg$lon + g$dx / 2, lat2 = gg$lat + g$dy / 2,
                    fillColor = pal(pmin(pmax(gg$value, dom[1]), dom[2])), fillOpacity = op * 0.7, stroke = FALSE, group = "Surface")
    }
    if (disp == "points") m <- add_points(m, mean(rng))
    else if (disp == "bubbles") {
      sv <- if (idx == "n") sqrt(d$n) else sqrt(d$n)
      rad <- rng[1] + (rng[2] - rng[1]) * (sv - min(sv)) / max(diff(range(sv)), 1e-9)
      m <- add_points(m, rad)
    } else if (disp == "cluster") m <- add_points(m, mean(rng), cluster = TRUE)
    else if (disp == "heatmap") {
      if (has_pkg("leaflet.extras")) {
        m <- leaflet.extras::addHeatmap(m, lng = d$longitude, lat = d$latitude, intensity = (val - dom[1]) / max(diff(dom), 1e-9),
                                        radius = input$sp_heat_radius %||% 35, blur = 0.8 * (input$sp_heat_radius %||% 35), max = 1,
                                        gradient = viridis_like(input$sp_palette %||% "viridis", 6))
      } else m <- add_surface(m)
      m <- add_labels_only(m)
    } else if (disp == "idw") { m <- add_surface(m); m <- add_labels_only(m) }
    else if (disp == "idw_points") { m <- add_surface(m); m <- add_points(m, rng[1]) }
    rs <- ref_sites()
    if (isTRUE(input$sp_show_ref) && !is.null(rs))
      m <- addCircleMarkers(m, lng = rs$lon, lat = rs$lat, radius = 6, color = COL_REF, weight = 2.5, fill = FALSE, dashArray = "4",
                            label = paste("Reference:", rs$Station), group = "Reference sites")
    if (isTRUE(input$sp_legend)) m <- addLegend(m, "bottomright", pal = pal, values = dom, title = INDEX_LABELS[[idx]], opacity = 0.9)
    if (isTRUE(input$sp_minimap)) m <- addMiniMap(m, tiles = input$sp_basemap %||% "CartoDB.DarkMatter", toggleDisplay = TRUE, minimized = FALSE)
    if (isTRUE(input$sp_scalebar)) m <- addScaleBar(m, position = "bottomleft")
    m
  })
  output$sp_map_explain <- renderUI({
    d <- sp_data(); req(d, nrow(d)); idx <- input$sp_index %||% "PI"; v <- d[[idx]]
    if (all(!is.finite(v))) { idx <- "PI"; v <- d$PI }
    w <- which.min(v); b <- which.max(v)
    tagList(
      div(class = "kpi-row", style = "grid-template-columns:1fr;",
          kpi("Stations shown", nrow(d), if (identical(input$sp_year, "__all__") || is.null(input$sp_year)) "all years pooled" else paste("year", input$sp_year)),
          kpi(paste("Mean", INDEX_LABELS[[idx]]), fmt(mean(v, na.rm = TRUE), 3), sprintf("range %s - %s", fmt(min(v, na.rm = TRUE), 3), fmt(max(v, na.rm = TRUE), 3)))),
      explain_box(sprintf("Lowest %s at <b>%s</b>, highest at <b>%s</b>. ", INDEX_LABELS[[idx]], d$Station[w], d$Station[b]),
                  "Click a station for its full PI / EQR card. Use <i>Station names</i> to toggle permanent labels, and <i>Display</i> to switch between points, bubbles (size = sample size), heatmap, interpolated surface or clusters.",
                  if ((input$sp_display %||% "") == "heatmap" && !has_pkg("leaflet.extras")) "<br/><b>Note:</b> the heatmap needs the 'leaflet.extras' package - an interpolated surface is shown instead." else "",
                  if ((input$sp_display %||% "") %in% c("idw", "idw_points")) "<br/>The IDW surface is an interpolation between stations - treat areas far from any station with caution." else ""))
  })

  # ---------------------------------------------------------- animation
  anim_data <- reactive({
    req(rv$res); idx <- input$anim_index %||% "PI"; step <- input$anim_step %||% "Year"
    if (idx == "PI") {
      d <- if (step == "Year") S$station_year_pi() else pi_by_group(S$points(), c("Station", "Year", "Season"))
      if (is.null(d)) return(NULL); d$value <- d$PI
    } else {
      validate(need(!is.null(rv$eqr$samples), "Compute the EQR first."))
      s <- rv$eqr$samples; s <- s[is.finite(s$value) & is.finite(s$Year), ]; s$Season <- season_of(s$Month)
      by <- if (step == "Year") c("Station", "Year") else c("Station", "Year", "Season")
      d <- s %>% dplyr::group_by(dplyr::across(dplyr::all_of(by))) %>%
        dplyr::summarise(n = dplyr::n(), v = centre_stat(value, rv$eqr$stat), latitude = mean(latitude, na.rm = TRUE), longitude = mean(longitude, na.rm = TRUE), .groups = "drop") %>% as.data.frame()
      d$value <- eqr_values(d$v, rv$eqr$assess$ref_vals, rv$eqr$assess$ref_centre, rv$eqr$mode, rv$eqr$opts)
    }
    d <- d[is.finite(d$latitude) & is.finite(d$longitude) & is.finite(d$value), ]
    if (!nrow(d)) return(NULL)
    if (step == "Year") { d$frame <- factor(d$Year, levels = sort(unique(d$Year))) }
    else {
      d$frame_key <- d$Year * 10 + as.integer(d$Season); lab <- paste(d$Year, d$Season)
      lev <- unique(lab[order(d$frame_key)]); d$frame <- factor(lab, levels = lev)
    }
    d <- d[order(d$frame), ]
    d
  })
  output$sp_anim <- renderPlotly({
    d <- anim_data(); if (is.null(d)) return(empty_plot("Needs Test data with coordinates and Year information."))
    idx <- input$anim_index %||% "PI"; spd <- input$anim_speed %||% 900; style <- input$anim_style %||% "glow"
    cs <- list(c(0, "#ff4d6d"), c(0.5, "#ffd166"), c(0.8, "#2ee6a6"), c(1, "#00c2ff"))
    d$size <- 10 + 18 * sqrt(d$n / max(d$n))
    d$txt <- sprintf("<b>%s</b> - %s<br>%s = %.3f<br>n = %d", d$Station, d$frame, idx, d$value, d$n)
    ctr <- list(lat = mean(range(d$latitude)), lon = mean(range(d$longitude)))
    span <- max(diff(range(d$longitude)), 2 * diff(range(d$latitude)), 0.2)
    zoom <- max(2, min(11, floor(log2(360 / span)) - 0.5))
    if (style == "density") {
      p <- plot_ly(d, type = "densitymapbox", lat = ~latitude, lon = ~longitude, z = ~value, frame = ~frame, radius = input$sp_heat_radius %||% 35,
                   colorscale = cs, zmin = 0, zmax = 1, text = ~txt, hoverinfo = "text", colorbar = list(title = idx)) %>%
        layout(mapbox = list(style = input$anim_map_style %||% "carto-darkmatter", center = ctr, zoom = zoom))
    } else if (style == "globe") {
      p <- plot_ly(d, type = "scattergeo", lat = ~latitude, lon = ~longitude, frame = ~frame, mode = "markers", text = ~txt, hoverinfo = "text",
                   marker = list(size = ~size, color = ~value, colorscale = cs, cmin = 0, cmax = 1, opacity = 0.9,
                                 line = list(color = "#e3eefb", width = 1), colorbar = list(title = idx))) %>%
        layout(geo = list(projection = list(type = "orthographic", rotation = list(lon = ctr$lon, lat = ctr$lat - 10), scale = max(1, min(40, 30 / span))),
                          showland = TRUE, landcolor = "#0e2a40", showocean = TRUE, oceancolor = "#041019", showcountries = TRUE, countrycolor = "#1f4d6e",
                          showcoastlines = TRUE, coastlinecolor = "#2ee6a6", bgcolor = "rgba(0,0,0,0)", showframe = FALSE,
                          lataxis = list(showgrid = TRUE, gridcolor = "#123a57"), lonaxis = list(showgrid = TRUE, gridcolor = "#123a57")))
    } else {
      p <- plot_ly(d, type = "scattermapbox", lat = ~latitude, lon = ~longitude, frame = ~frame, mode = "markers", hoverinfo = "skip", showlegend = FALSE,
                   marker = list(size = ~size * 2.4, color = ~value, colorscale = cs, cmin = 0, cmax = 1, opacity = 0.22)) %>%
        add_trace(type = "scattermapbox", lat = ~latitude, lon = ~longitude, frame = ~frame, mode = "markers+text", text = ~Station,
                  textposition = "top center", textfont = list(color = "#e3eefb", size = 11), hovertext = ~txt, hoverinfo = "text",
                  marker = list(size = ~size, color = ~value, colorscale = cs, cmin = 0, cmax = 1, opacity = 0.95, colorbar = list(title = idx)), showlegend = FALSE) %>%
        layout(mapbox = list(style = input$anim_map_style %||% "carto-darkmatter", center = ctr, zoom = zoom))
    }
    p %>% layout(paper_bgcolor = "rgba(0,0,0,0)", font = PL_FONT, margin = list(t = 10, b = 10, l = 10, r = 10)) %>%
      animation_opts(frame = spd, transition = round(spd * 0.5), redraw = TRUE, easing = "cubic-in-out") %>%
      animation_slider(currentvalue = list(prefix = "", font = list(color = "#2ee6a6", size = 18))) %>%
      animation_button(x = 0.02, xanchor = "left", y = 0.02, yanchor = "bottom") %>% config(displaylogo = FALSE)
  })
  output$sp_anim_explain <- renderUI({
    d <- anim_data(); req(d)
    yrs <- stats::aggregate(value ~ frame, d, mean)
    explain_box(sprintf("%d frames from %s to %s. Mean %s per frame ranges from %.3f (%s) to %.3f (%s). ", nrow(yrs), yrs$frame[1], yrs$frame[nrow(yrs)],
                        input$anim_index, min(yrs$value), yrs$frame[which.min(yrs$value)], max(yrs$value), yrs$frame[which.max(yrs$value)]),
                "Colour = index value (red = low, cyan = high); size = number of samples. Hover a station for details; change the style for a heat or globe view.")
  })

  # ---------------------------------------------------------- station dashboard
  output$sp_station_ts <- renderPlotly({
    req(rv$res, input$sp_station); s <- input$sp_station
    p <- S$station_year_pi(); p <- if (!is.null(p)) p[p$Station == s, ] else NULL
    e <- rv$eqr$station_year; e <- if (!is.null(e)) e[e$Station == s, ] else NULL
    if ((is.null(p) || !nrow(p)) && (is.null(e) || !nrow(e))) return(empty_plot("No yearly results for this station."))
    pl <- plot_ly()
    if (!is.null(p) && nrow(p)) pl <- pl %>% add_ribbons(data = p, x = ~Year, ymin = ~PI_lower, ymax = ~PI_upper, fillcolor = "rgba(0,194,255,.15)", line = list(color = "transparent"), name = "PI 95% CI") %>%
      add_trace(data = p, x = ~Year, y = ~PI, type = "scatter", mode = "lines+markers", name = "PI", line = list(color = COL_REF, width = 3), marker = list(size = 8))
    if (!is.null(e) && nrow(e)) pl <- pl %>% add_ribbons(data = e, x = ~Year, ymin = ~EQR_lower, ymax = ~EQR_upper, fillcolor = "rgba(255,209,102,.12)", line = list(color = "transparent"), name = "EQR 95% CI") %>%
      add_trace(data = e, x = ~Year, y = ~EQR, type = "scatter", mode = "lines+markers", name = paste(if (rv$eqr$mode == "standard") "Standard" else "Bi-directional", "EQR"),
                line = list(color = "#ffd166", width = 3), marker = list(size = 8, color = unname(EQR_CLASS_COLOURS[e$Class])))
    pl %>% pl_layout(xlab = "Year", ylab = "Index value", yaxis = list(range = c(0, 1.05)))
  })
  output$sp_station_card <- renderUI({
    req(input$sp_station); st <- S$stations(); req(st); r <- st[st$Station == input$sp_station, ]; req(nrow(r))
    p <- S$station_year_pi(); p <- if (!is.null(p)) p[p$Station == input$sp_station, ] else NULL
    mk <- if (!is.null(p) && nrow(p) >= 4) mann_kendall(p$PI, p$Year) else NULL
    rank <- rank(st$PI)[st$Station == input$sp_station]
    tagList(div(class = "kpi-row", style = "grid-template-columns:1fr 1fr;",
                kpi("PI", fmt(r$PI, 3), sprintf("[%s-%s] %s", fmt(r$PI_lower, 3), fmt(r$PI_upper, 3), r$Status %||% ""), PI_STATUS_COLOURS[[r$Status %||% "Moderate"]]),
                kpi("EQR", fmt(r$EQR, 3), if (is.finite(r$EQR)) sprintf("%s, %.0f%% conf.", r$Class, 100 * r$Confidence) else "not computed",
                    if (!is.na(r$Class)) EQR_CLASS_COLOURS[[r$Class]] else NULL)),
            explain_box(sprintf("Position %.4f N, %.4f E; %d Test samples. Ranked %d of %d stations by PI (1 = lowest). ", r$latitude, r$longitude, r$n, as.integer(rank), nrow(st)),
                        if (!is.null(mk)) sprintf("Annual PI trend: <b>%s</b> (Sen slope %+.4f / yr, p %s).", tolower(mk$trend), mk$sen, fmt_p(mk$p)) else "Too few years for a trend test.",
                        title = "Station profile"))
  })

  # ---------------------------------------------------------- spatial statistics
  sp_stats <- reactive({
    d <- S$stations(); req(d); d <- d[is.finite(d$latitude) & is.finite(d$longitude), ]
    validate(need(nrow(d) >= 5, "Spatial statistics need at least 5 stations with coordinates."))
    list(d = d, mi_pi = morans_i(d$PI, d$latitude, d$longitude),
         mi_eqr = if (any(is.finite(d$EQR))) morans_i(d$EQR, d$latitude, d$longitude) else NULL,
         gi = getis_ord_gi(d$PI, d$latitude, d$longitude))
  })
  output$sp_moran <- renderUI({
    s <- sp_stats(); one <- function(mi, lab) if (is.null(mi) || !is.finite(mi$I)) kpi(paste("Moran's I -", lab), "n/a") else
      kpi(paste("Moran's I -", lab), fmt(mi$I, 3), sprintf("expected %.3f, p %s - %s", mi$expected, fmt_p(mi$p),
          if (mi$p < 0.05) (if (mi$I > mi$expected) "spatially clustered" else "spatially dispersed") else "no spatial structure"))
    tagList(div(class = "kpi-row", one(s$mi_pi, "PI"), one(s$mi_eqr, "EQR")),
            explain_box("Moran's I measures spatial autocorrelation with inverse-distance weights: positive values mean nearby stations have similar index values (a regional pattern, e.g. a coastal gradient); values near the expectation mean station values are spatially independent. ",
                        "Significance is assessed by 499 random permutations of values among stations."))
  })
  output$sp_gi_plot <- renderPlotly({
    s <- sp_stats(); d <- s$d; d$gi <- s$gi; d <- d[order(d$gi), ]; d$Station <- factor(d$Station, levels = d$Station)
    d$type <- ifelse(d$gi > 1.96, "Hot spot (high PI)", ifelse(d$gi < -1.96, "Cold spot (low PI)", "Not significant"))
    plot_ly(d, x = ~gi, y = ~Station, type = "bar", orientation = "h", color = ~type,
            colors = c("Hot spot (high PI)" = COL_IN, "Cold spot (low PI)" = COL_OUT, "Not significant" = "#5b6b7a"),
            hovertemplate = "%{y}: Gi* z = %{x:.2f}<extra></extra>") %>%
      pl_layout(xlab = "Gi* z-score", ylab = NULL,
                shapes = lapply(c(-1.96, 1.96), function(v) list(type = "line", x0 = v, x1 = v, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#fff", dash = "dot"))))
  })
  output$sp_gi_plot_explain <- renderUI({
    s <- sp_stats(); d <- s$d
    hot <- d$Station[s$gi > 1.96]; cold <- d$Station[s$gi < -1.96]
    explain_box("Getis-Ord Gi* compares each station's neighbourhood (stations within the median inter-station distance) with the study-area mean. ",
                if (length(cold)) sprintf("Cold spots - clusters of <b>low PI</b>, priority areas for management: <b>%s</b>. ", paste(cold, collapse = ", ")) else "No significant cold spots. ",
                if (length(hot)) sprintf("Hot spots - clusters of <b>high PI</b> (near-reference conditions): <b>%s</b>.", paste(hot, collapse = ", ")) else "No significant hot spots.")
  })
  output$sp_gradient <- renderPlotly({
    s <- sp_stats(); d <- s$d
    mk <- function(x, lab) {
      f <- stats::lm(d$PI ~ x); xx <- seq(min(x), max(x), length.out = 50)
      plot_ly() %>% add_trace(x = x, y = d$PI, type = "scatter", mode = "markers+text", text = d$Station, textposition = "top center",
                               textfont = list(size = 9, color = "#a9c6df"), marker = list(size = 10, color = d$PI, colorscale = "Viridis", cmin = 0, cmax = 1), showlegend = FALSE) %>%
        add_trace(x = xx, y = stats::coef(f)[1] + stats::coef(f)[2] * xx, type = "scatter", mode = "lines", line = list(color = "#ffd166", dash = "dash"),
                  name = sprintf("%s: slope %.3f, R2 %.2f", lab, stats::coef(f)[2], summary(f)$r.squared)) %>% pl_layout(xlab = lab, ylab = "PI")
    }
    subplot(mk(d$latitude, "Latitude"), mk(d$longitude, "Longitude"), nrows = 1, titleX = TRUE, titleY = TRUE, margin = 0.06)
  })

  # ---------------------------------------------------------- table & exports
  output$sp_station_tbl <- renderDT({ req(rv$res); dt_table(S$stations(), page = 15) })
  output$dl_stations_csv <- downloadHandler(function() paste0("PI-EI_stations_", Sys.Date(), ".csv"),
                                            function(file) utils::write.csv(S$stations(), file, row.names = FALSE))
  output$dl_geojson <- downloadHandler(function() paste0("PI-EI_stations_", Sys.Date(), ".geojson"), function(file) {
    d <- S$stations(); d <- d[is.finite(d$latitude) & is.finite(d$longitude), ]
    feats <- lapply(seq_len(nrow(d)), function(i) {
      props <- as.list(d[i, setdiff(names(d), c("latitude", "longitude"))]); props <- lapply(props, function(v) if (is.factor(v)) as.character(v) else v)
      list(type = "Feature", geometry = list(type = "Point", coordinates = c(d$longitude[i], d$latitude[i])), properties = props)
    })
    writeLines(jsonlite::toJSON(list(type = "FeatureCollection", features = feats), auto_unbox = TRUE, na = "null", digits = 6), file)
  })
  output$dl_kml <- downloadHandler(function() paste0("PI-EI_stations_", Sys.Date(), ".kml"), function(file) {
    d <- S$stations(); d <- d[is.finite(d$latitude) & is.finite(d$longitude), ]
    pm <- vapply(seq_len(nrow(d)), function(i) sprintf("<Placemark><name>%s</name><description><![CDATA[PI %s (%s); EQR %s (%s); n = %s]]></description><Point><coordinates>%f,%f,0</coordinates></Point></Placemark>",
                                                     d$Station[i], fmt(d$PI[i], 3), d$Status[i], fmt(d$EQR[i], 3), d$Class[i], d$n[i], d$longitude[i], d$latitude[i]), "")
    writeLines(c('<?xml version="1.0" encoding="UTF-8"?>', '<kml xmlns="http://www.opengis.net/kml/2.2"><Document><name>PI-EI stations</name>', pm, "</Document></kml>"), file)
  })
}

#############################################################################
#  SERVER - ENVIRONMENT, AI/ML DRIVERS, POLICY & MANAGEMENT
#############################################################################
server_env <- function(input, output, session, rv, S) {

  read_env <- function(f) if (is.null(f)) NULL else tryCatch({
    r <- read_any(f$datapath, f$name)
    showNotification(sprintf("Environmental file '%s' imported: %d rows, %d numeric variables.", f$name, nrow(r$data), length(numeric_vars(r$data))), type = "message")
    fill_station(r$data)
  }, error = function(e) { showNotification(paste("Environmental file:", conditionMessage(e)), type = "error", duration = 10); NULL })
  observeEvent(input$env_ref_file, rv$env_ref_up <- read_env(input$env_ref_file))
  observeEvent(input$env_test_file, rv$env_test_up <- read_env(input$env_test_file))

  # environmental tables for Reference (period) and Test sites
  env_tables <- reactive({
    if (identical(input$env_source, "upload")) {
      validate(need(!is.null(rv$env_ref_up) || !is.null(rv$env_test_up), "Upload at least one environmental file."))
      list(ref = rv$env_ref_up, test = rv$env_test_up)
    } else {
      req(rv$ref, rv$test)
      list(ref = fill_station(tryCatch(S$ref_period_data(), error = function(e) rv$ref)), test = fill_station(rv$test))
    }
  })
  observe({
    et <- tryCatch(env_tables(), error = function(e) NULL); if (is.null(et)) return()
    v <- unique(c(numeric_vars(et$ref), numeric_vars(et$test)))
    if (!is.null(et$ref) && !is.null(et$test)) v <- intersect(numeric_vars(et$ref), numeric_vars(et$test))
    guess <- guess_env_vars(v); cur <- isolate(input$env_vars)
    sel <- if (length(intersect(cur, v))) intersect(cur, v) else if (length(guess)) guess else utils::head(v, 6)
    updateSelectizeInput(session, "env_vars", choices = v, selected = sel)
    updateSelectizeInput(session, "ml_drivers", choices = v, selected = if (length(intersect(isolate(input$ml_drivers), v))) intersect(isolate(input$ml_drivers), v) else sel)
    updateSelectInput(session, "env_ts_var", choices = sel, selected = keep_sel(isolate(input$env_ts_var), sel))
    yrs <- range(c(et$ref$Year, et$test$Year), na.rm = TRUE)
    if (all(is.finite(yrs))) {
      mid <- floor(mean(yrs))
      updateSliderInput(session, "env_periodA", min = yrs[1], max = yrs[2], value = c(yrs[1], mid))
      updateSliderInput(session, "env_periodB", min = yrs[1], max = yrs[2], value = c(mid + 1, yrs[2]))
    }
  })
  env_vars <- reactive({ req(length(input$env_vars) >= 1); input$env_vars })

  # ---------------------------------------------------------- site comparison
  site_tab <- reactive({ et <- env_tables(); req(et$ref, et$test); compare_groups(et$ref, et$test, env_vars(), "Reference", "Test") })
  output$env_site_tbl <- renderDT(dt_table(site_tab(), page = 12))
  output$env_site_plot <- renderPlotly({
    et <- env_tables(); if (is.null(et$ref) || is.null(et$test)) return(empty_plot("Needs environmental data for both Reference and Test sites."))
    v <- env_vars()
    long <- do.call(rbind, lapply(v, function(x) {
      a <- suppressWarnings(as.numeric(et$ref[[x]])); b <- suppressWarnings(as.numeric(et$test[[x]])); all <- c(a, b)
      m <- stats::median(all, na.rm = TRUE); s <- stats::mad(all, na.rm = TRUE); if (!is.finite(s) || s == 0) s <- stats::sd(all, na.rm = TRUE)
      rbind(data.frame(Variable = x, Site = "Reference", z = (a - m) / s), data.frame(Variable = x, Site = "Test", z = (b - m) / s))
    }))
    long <- long[is.finite(long$z) & abs(long$z) < 8, ]
    # split violins: Reference on the left half, Test on the right half of each variable
    plot_ly() %>%
      add_trace(data = long[long$Site == "Reference", ], x = ~Variable, y = ~z, type = "violin", side = "negative", name = "Reference",
                line = list(color = COL_REF), fillcolor = "rgba(0,194,255,0.35)", meanline = list(visible = TRUE), points = FALSE, spanmode = "hard") %>%
      add_trace(data = long[long$Site == "Test", ], x = ~Variable, y = ~z, type = "violin", side = "positive", name = "Test",
                line = list(color = COL_TEST), fillcolor = "rgba(255,107,154,0.35)", meanline = list(visible = TRUE), points = FALSE, spanmode = "hard") %>%
      pl_layout(xlab = NULL, ylab = "Robust z-score (pooled median / MAD)")
  })
  output$env_site_plot_explain <- renderUI({
    s <- site_tab(); req(nrow(s))
    big <- s[s$Wilcoxon_p_adj < 0.05 & abs(s$Cliffs_delta) >= 0.33, ]
    explain_box("Variables are standardised on the pooled data so that different units can be compared on one axis. ",
                if (nrow(big)) sprintf("Medium-to-large, significant differences between Test and Reference conditions: %s. ",
                                       paste(sprintf("<b>%s</b> (%+.0f%%)", big$Variable, big$Change_pct), collapse = ", ")) else "No variable differs with at least a medium effect size. ",
                "These are the candidate pressures to test in the AI / ML driver analysis.")
  })

  # ---------------------------------------------------------- period comparison
  period_tab <- reactive({
    et <- env_tables(); d <- switch(input$env_period_data %||% "test", test = et$test, ref = et$ref,
                                    both = rbind(et$ref[, intersect(names(et$ref), names(et$test))], et$test[, intersect(names(et$ref), names(et$test))]))
    validate(need(!is.null(d) && "Year" %in% names(d), "The selected dataset needs a Year column."))
    A <- d[d$Year >= input$env_periodA[1] & d$Year <= input$env_periodA[2], , drop = FALSE]
    B <- d[d$Year >= input$env_periodB[1] & d$Year <= input$env_periodB[2], , drop = FALSE]
    validate(need(nrow(A) >= 3 && nrow(B) >= 3, "Each period needs at least 3 samples."))
    compare_groups(A, B, env_vars(), paste(input$env_periodA, collapse = "-"), paste(input$env_periodB, collapse = "-"))
  })
  output$env_period_tbl <- renderDT(dt_table(period_tab(), page = 12))
  output$env_period_plot <- renderPlotly({
    s <- period_tab(); if (!nrow(s)) return(empty_plot())
    s <- s[order(s$Cliffs_delta), ]; s$Variable <- factor(s$Variable, levels = s$Variable)
    plot_ly(s, y = ~Variable, x = ~Cliffs_delta, type = "bar", orientation = "h",
            marker = list(color = ifelse(s$Wilcoxon_p_adj < 0.05, ifelse(s$Cliffs_delta > 0, "#ff8c42", "#4cc9f0"), "#5b6b7a")),
            hovertext = ~sprintf("%s: delta %.2f (%s), change %+.1f%%, adj. p %s", Variable, Cliffs_delta, Effect, Change_pct, signif(Wilcoxon_p_adj, 3)), hoverinfo = "text") %>%
      pl_layout(xlab = "Cliff's delta (Period B vs Period A)", ylab = NULL, xaxis = list(range = c(-1, 1)))
  })
  output$env_period_plot_explain <- renderUI({
    s <- period_tab(); req(nrow(s)); sig <- s[s$Wilcoxon_p_adj < 0.05, ]
    explain_box(sprintf("Period B (%s) compared with Period A (%s). ", paste(input$env_periodB, collapse = "-"), paste(input$env_periodA, collapse = "-")),
                if (nrow(sig)) paste0("Significant changes: ", paste(sprintf("%s %s (%+.0f%%)", sig$Variable, ifelse(sig$Cliffs_delta > 0, "increased", "decreased"), sig$Change_pct), collapse = "; "), ". ")
                else "No significant change between the two periods. ",
                "Seasonal sampling differences between periods can mimic change - compare the coverage plots in Data Overview.")
  })

  # ---------------------------------------------------------- trends & anomalies
  annual_env <- reactive({
    et <- env_tables(); v <- env_vars(); cols <- c("Year", v)
    d <- rbind(if (!is.null(et$ref) && all(cols %in% names(et$ref))) et$ref[, cols], if (!is.null(et$test) && all(cols %in% names(et$test))) et$test[, cols])
    validate(need(!is.null(d) && nrow(d), "Needs a Year column and the selected variables."))
    d %>% dplyr::group_by(Year) %>% dplyr::summarise(dplyr::across(dplyr::all_of(v), ~ stats::median(.x, na.rm = TRUE)), .groups = "drop") %>% as.data.frame()
  })
  output$env_anomaly <- renderPlotly({
    a <- annual_env(); v <- env_vars()
    Z <- sapply(v, function(x) (a[[x]] - mean(a[[x]], na.rm = TRUE)) / stats::sd(a[[x]], na.rm = TRUE))
    Z <- matrix(Z, nrow = nrow(a), dimnames = list(a$Year, v))
    plot_ly(x = a$Year, y = v, z = t(Z), type = "heatmap", zmid = 0, zmin = -3, zmax = 3,
            colorscale = list(c(0, "#2c7fb8"), c(0.5, "#0b2236"), c(1, "#ff4d6d")), colorbar = list(title = "z"),
            hovertemplate = "%{y} %{x}: z = %{z:.2f}<extra></extra>") %>% pl_layout(xlab = "Year", ylab = NULL)
  })
  output$env_anomaly_explain <- renderUI({
    a <- annual_env(); v <- env_vars()
    tt <- do.call(rbind, lapply(v, function(x) { mk <- mann_kendall(a[[x]], a$Year); data.frame(v = x, trend = mk$trend, sen = mk$sen, p = mk$p) }))
    sig <- tt[is.finite(tt$p) & tt$p < 0.05, ]
    explain_box("Each cell is the annual median expressed as a z-score relative to the whole record: red = higher than usual, blue = lower. ",
                if (nrow(sig)) paste0("Significant monotonic trends (Mann-Kendall): ", paste(sprintf("<b>%s</b> %s (Sen %+.3g / yr)", sig$v, ifelse(sig$sen > 0, "increasing", "decreasing"), sig$sen), collapse = "; "), ".")
                else "No environmental variable shows a significant monotonic trend.")
  })
  output$env_ts <- renderPlotly({
    req(input$env_ts_var); et <- env_tables(); v <- input$env_ts_var
    mk <- function(d, lab) if (!is.null(d) && v %in% names(d) && "Year" %in% names(d)) data.frame(Site = lab, Year = d$Year, x = suppressWarnings(as.numeric(d[[v]]))) else NULL
    d <- rbind(mk(et$ref, "Reference"), mk(et$test, "Test")); if (is.null(d)) return(empty_plot("Needs a Year column."))
    d <- d[is.finite(d$x) & is.finite(d$Year), ]
    if (!nrow(d)) return(empty_plot())
    a <- d %>% dplyr::group_by(Site, Year) %>% dplyr::summarise(m = stats::median(x), .groups = "drop")
    all <- stats::aggregate(m ~ Year, a, mean); mk2 <- mann_kendall(all$m, all$Year); tt <- range(all$Year)
    plot_ly(a, x = ~Year, y = ~m, color = ~Site, colors = c(COL_REF, COL_TEST), type = "scatter", mode = "lines+markers", line = list(width = 2.5)) %>%
      add_trace(x = tt, y = mk2$intercept + mk2$sen * tt, type = "scatter", mode = "lines", name = sprintf("Sen %+.3g/yr (p %s)", mk2$sen, fmt_p(mk2$p)),
                line = list(color = "#ffd166", dash = "dash"), inherit = FALSE) %>%
      pl_layout(xlab = "Year", ylab = paste("Annual median", v))
  })

  # ---------------------------------------------------------- ML drivers
  ml_env_df <- reactive({
    # environmental values aligned to Test rows (.row_id)
    if (!identical(input$env_source, "upload")) return(fill_station(rv$test))
    req(rv$test); validate(need(!is.null(rv$env_test_up), "Upload the Test-site environmental file."))
    keys <- switch(input$env_join %||% "sym", sym = c("Station", "Year", "Month"), ym = c("Year", "Month"), sy = c("Station", "Year"), y = "Year")
    tb <- fill_station(rv$test); en <- rv$env_test_up
    keys <- intersect(keys, intersect(names(tb), names(en))); validate(need(length(keys) > 0, "No common keys to join the environmental file."))
    agg <- en %>% dplyr::group_by(dplyr::across(dplyr::all_of(keys))) %>%
      dplyr::summarise(dplyr::across(dplyr::all_of(intersect(env_vars(), names(en))), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
    ctx <- intersect(c("Station", "Year", "Month"), names(tb))
    merge(tb[, unique(c(".row_id", ctx)), drop = FALSE], agg, by = keys, all.x = TRUE)
  })
  observeEvent(input$run_ml, {
    if (is.null(rv$res)) { showNotification("Run the PI analysis first.", type = "warning"); return() }
    if (input$ml_response == "EQR" && is.null(rv$eqr)) { showNotification("Compute the EQR first.", type = "warning"); return() }
    drv <- input$ml_drivers; if (length(drv) < 1) { showNotification("Choose at least one candidate driver.", type = "warning"); return() }
    withProgress(message = "Training driver model", value = 0.2, {
      tab <- build_driver_table(rv$res$points, rv$eqr$samples, ml_env_df(), drv, input$ml_level, input$ml_response, isTRUE(input$ml_season))
      if (is.null(tab) || nrow(tab) < 15) { showNotification("Not enough matched observations for modelling (need >= 15).", type = "error"); return() }
      preds <- intersect(c(drv, if (isTRUE(input$ml_season) && input$ml_level == "sample") c("Season_sin", "Season_cos")), names(tab))
      incProgress(0.3, detail = "Cross-validating")
      m <- driver_model(tab, preds, input$ml_model, ntree = input$ml_trees %||% 500)
      if (!is.null(m$error)) { showNotification(m$error, type = "error"); return() }
      m$table <- tab; m$response <- input$ml_response; m$level <- input$ml_level
      rv$ml <- m
    })
    showNotification(sprintf("%s fitted on %d observations.", rv$ml$model, rv$ml$n), type = "message")
  })
  need_ml <- function() validate(need(!is.null(rv$ml), "Choose drivers and press 'Run driver analysis'."))
  output$ml_kpis <- renderUI({
    need_ml(); m <- rv$ml; pf <- m$performance
    div(class = "kpi-row",
        kpi("Model", m$model, sprintf("%s ~ drivers, unit: %s", m$response, gsub("_", "-", m$level))),
        if (pf$type == "regression") kpi("Cross-validated R2", fmt(pf$R2, 3), sprintf("RMSE %s", fmt(pf$RMSE, 4)),
                                         if (is.finite(pf$R2) && pf$R2 > 0.3) COL_IN else "#ffd166")
        else kpi("Cross-validated AUC", fmt(pf$AUC, 3), sprintf("accuracy %.1f%%", 100 * pf$Accuracy), if (is.finite(pf$AUC) && pf$AUC > 0.7) COL_IN else "#ffd166"),
        kpi("Top driver", m$importance$Driver[1], sprintf("%.0f%% of importance, %s effect", m$importance$Importance[1], tolower(m$importance$Effect[1]))),
        kpi("Observations", m$n, "after matching biology and environment"))
  })
  output$ml_importance <- renderPlotly({
    need_ml(); im <- rv$ml$importance; im <- im[order(im$Importance), ]; im$Driver <- factor(im$Driver, levels = im$Driver)
    plot_ly(im, x = ~Importance, y = ~Driver, type = "bar", orientation = "h",
            marker = list(color = ifelse(im$Spearman_rho > 0.1, COL_IN, ifelse(im$Spearman_rho < -0.1, COL_OUT, "#8fb3d1")),
                          line = list(color = "#fff", width = 0.5)),
            hovertext = ~sprintf("%s: %.1f%% importance<br>Spearman rho %.2f (%s)<br>estimated threshold ~ %s", Driver, Importance, Spearman_rho, Effect, Threshold_est), hoverinfo = "text") %>%
      pl_layout(xlab = "Relative permutation importance (%)", ylab = NULL)
  })
  output$ml_importance_explain <- renderUI({
    need_ml(); m <- rv$ml; im <- m$importance; pf <- m$performance
    skill <- if (pf$type == "regression") pf$R2 else (pf$AUC - 0.5) * 2
    explain_box(sprintf("Importance = loss of predictive accuracy when a driver's values are randomly shuffled (5 permutations each). Green = higher values associated with a <b>higher</b> %s; red = with a <b>lower</b> %s. ", m$response, m$response),
      sprintf("The three most influential drivers are <b>%s</b>. ", paste(utils::head(im$Driver, 3), collapse = ", ")),
      if (!is.finite(skill) || skill < 0.1) "<b>Caution:</b> cross-validated skill is very low, so these rankings are weakly supported - the drivers may not be among the selected variables, or the response may be dominated by noise. "
      else if (skill < 0.3) "Model skill is modest - treat rankings as indicative. " else "Model skill is good - rankings are reasonably robust. ",
      "Associations are correlative; confirm mechanisms with targeted studies before attributing causality.")
  })
  output$ml_pdp <- renderPlotly({
    need_ml(); pd <- rv$ml$pdp; top <- utils::head(rv$ml$importance$Driver, 6); pd <- pd[pd$driver %in% top, ]
    plots <- lapply(top, function(v) {
      s <- pd[pd$driver == v, ]
      plot_ly(s, x = ~x, y = ~yhat, type = "scatter", mode = "lines", line = list(color = COL_IN, width = 3, shape = "spline"), name = v, showlegend = FALSE) %>%
        pl_layout(xlab = v, ylab = NULL)
    })
    subplot(plots, nrows = ceiling(length(plots) / 3), titleX = TRUE, margin = c(0.04, 0.04, 0.09, 0.09)) %>%
      layout(annotations = list(list(text = paste("Predicted", rv$ml$response), x = -0.06, y = 0.5, xref = "paper", yref = "paper", textangle = -90, showarrow = FALSE, font = list(color = "#a9c6df"))))
  })
  output$ml_obs_pred <- renderPlotly({
    need_ml(); m <- rv$ml; d <- data.frame(obs = m$observed, pred = m$predicted)
    if (m$binary) {
      d$cls <- ifelse(d$obs == 1, "Inside envelope", "Outside envelope")
      return(plot_ly(d, x = ~pred, color = ~cls, colors = c(COL_IN, COL_OUT), type = "histogram", opacity = 0.65, nbinsx = 40) %>%
               layout(barmode = "overlay") %>% pl_layout(xlab = "Cross-validated probability of being inside", ylab = "Observations"))
    }
    plot_ly(d, x = ~pred, y = ~obs, type = "scatter", mode = "markers", marker = list(color = COL_REF, size = 7, opacity = 0.7)) %>%
      add_trace(x = range(d$pred, na.rm = TRUE), y = range(d$pred, na.rm = TRUE), type = "scatter", mode = "lines", line = list(color = "#ffd166", dash = "dash"), name = "1:1", inherit = FALSE) %>%
      pl_layout(xlab = "Cross-validated prediction", ylab = paste("Observed", m$response))
  })
  output$ml_changepoint <- renderPlotly({
    req(rv$res); a <- S$annual_pi(); if (is.null(a) || nrow(a) < 6) return(empty_plot("Needs at least 6 years."))
    pt <- pettitt_test(a$PI, a$Year)
    p <- plot_ly(a, x = ~Year, y = ~PI, type = "scatter", mode = "lines+markers", name = "Annual PI", line = list(color = COL_REF, width = 3))
    ae <- tryCatch(annual_env(), error = function(e) NULL)
    if (!is.null(ae)) for (v in utils::head(env_vars(), 4)) {
      z <- (ae[[v]] - min(ae[[v]], na.rm = TRUE)) / diff(range(ae[[v]], na.rm = TRUE))
      p <- p %>% add_trace(x = ae$Year, y = z, type = "scatter", mode = "lines", name = paste(v, "(scaled 0-1)"), line = list(width = 1.5, dash = "dot"), inherit = FALSE)
    }
    sh <- if (is.finite(pt$p) && pt$p < 0.1) list(list(type = "line", x0 = pt$time + 0.5, x1 = pt$time + 0.5, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#ffd166", width = 2))) else list()
    p %>% pl_layout(xlab = "Year", ylab = "PI / scaled driver", shapes = sh)
  })
  output$ml_changepoint_explain <- renderUI({
    req(rv$res); a <- S$annual_pi(); req(a, nrow(a) >= 6); pt <- pettitt_test(a$PI, a$Year)
    ae <- tryCatch(annual_env(), error = function(e) NULL)
    cps <- if (!is.null(ae)) vapply(env_vars(), function(v) { r <- pettitt_test(ae[[v]], ae$Year); if (is.finite(r$p) && r$p < 0.05) sprintf("%s (%s)", v, r$time) else NA_character_ }, "") else character(0)
    cps <- stats::na.omit(cps)
    explain_box(if (is.finite(pt$p) && pt$p < 0.05) sprintf("The annual PI shows a change-point after <b>%s</b> (Pettitt p %s; mean %.3f before vs %.3f after). ", pt$time, fmt_p(pt$p), pt$before, pt$after)
                else "No significant change-point in the annual PI. ",
                if (length(cps)) sprintf("Environmental change-points: %s. Drivers whose change-point coincides with or precedes the PI change-point are plausible triggers of a regime shift.", paste(cps, collapse = ", "))
                else "No environmental variable shows a significant change-point.")
  })

  # ---------------------------------------------------------- policy
  policy <- reactive({
    need_ml(); ch <- tryCatch(site_tab(), error = function(e) NULL)
    policy_recommendations(rv$ml$importance, ch, input$policy_region %||% "eu", rv$ml$performance)
  })
  S$policy <- policy
  output$policy_cards <- renderUI({
    if (is.null(rv$ml)) return(explain_box("Run the <b>AI / ML Driver Analysis</b> first. Recommendations are generated from the ranked drivers, the direction of their change between Reference and Test sites, and the selected regional policy framework.", title = "How this works"))
    pr <- policy(); req(pr)
    tagList(
      div(class = "rec-card", h5(icon("landmark"), " Applicable framework"), p(pr$framework),
          p(HTML(sprintf("Evidence confidence: <b>%s</b> (model skill %s). %s", pr$confidence, fmt(pr$skill, 2),
                         if (pr$confidence == "Low") "Recommendations below are precautionary and should be validated with expert judgement and additional data." else "")))),
      lapply(pr$recommendations, function(r) {
        arrow <- switch(r$direction, up = "arrow-trend-up", down = "arrow-trend-down", "minus")
        div(class = "rec-card",
            h5(icon(arrow), sprintf(" %s - %s", r$driver, r$pressure)),
            div(span(class = "badge-soft", sprintf("importance %.0f%%", r$importance)), span(class = "badge-soft", paste("effect:", tolower(r$effect))),
                span(class = "badge-soft", sprintf("change vs reference: %s", switch(r$direction, up = "increase", down = "decrease", "stable"))),
                if (is.finite(r$threshold)) span(class = "badge-soft", sprintf("response threshold ~ %s", signif(r$threshold, 3)))),
            tags$ul(style = "margin-top:.5rem;", lapply(r$measures, function(x) tags$li(x))))
      }),
      div(class = "rec-card", h5(icon("triangle-exclamation"), " Caveats"),
          tags$ul(tags$li("Driver rankings are correlative and limited to the variables supplied; unmeasured pressures (fishing, invasive species, hydrography) may matter."),
                  tags$li("Thresholds are approximate locations of the steepest modelled response, not regulatory limits."),
                  tags$li("Measures are drawn from established regional frameworks; local feasibility, cost-effectiveness and legal context must be assessed by the competent authority.")))
    )
  })
  output$dl_policy <- downloadHandler(function() paste0("PI-EI_policy_brief_", Sys.Date(), ".md"), function(file) {
    pr <- policy()
    L <- c("# Policy and management brief", "", paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
           "## Framework", pr$framework, "", sprintf("Evidence confidence: **%s** (model skill %s)", pr$confidence, fmt(pr$skill, 2)), "")
    for (r in pr$recommendations) L <- c(L, sprintf("## %s - %s", r$driver, r$pressure),
                                         sprintf("Importance %.0f%%; effect %s; change vs reference: %s", r$importance, tolower(r$effect), r$direction), "",
                                         paste("-", r$measures), "")
    writeLines(L, file)
  })
}

#############################################################################
#  REPORTING: static figures, executive summary, report rendering, exports
#############################################################################
theme_report <- function() {
  theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold", colour = "#0b2a44"), plot.subtitle = element_text(colour = "#4a6178"),
          panel.grid.minor = element_blank(), legend.position = "bottom", strip.text = element_text(face = "bold"))
}

rep_fig_envelope <- function(R) {
  r <- R$res; ref <- r$processed$reference; tst <- r$processed$test; tst$Status <- ifelse(r$points$inside_p12, "Inside", "Outside")
  hull <- as.data.frame(r$envelope$hull); names(hull) <- c("x", "y")
  ggplot() +
    stat_density_2d_filled(data = ref, aes(y1, y2), alpha = 0.55, bins = 9, show.legend = FALSE) +
    scale_fill_manual(values = grDevices::colorRampPalette(c("#ffffff", "#bfe6f2", "#58b6d0", "#0f6c8c"))(9)) +
    geom_polygon(data = hull, aes(x, y), fill = NA, colour = "#0b8f6a", linewidth = 1) +
    geom_point(data = ref, aes(y1, y2), colour = "#1e88c8", size = 0.8, alpha = 0.5) +
    geom_point(data = tst, aes(y1, y2, colour = Status, shape = Status), size = 1.8, alpha = 0.85) +
    scale_colour_manual(values = c(Inside = "#12a37a", Outside = "#d7263d")) + scale_shape_manual(values = c(Inside = 16, Outside = 18)) +
    labs(title = sprintf("Reference envelope and Test observations (PI = %.3f)", r$PI), x = sprintf("log(%s + c)", r$param1), y = sprintf("log(%s + c)", r$param2),
         colour = NULL, shape = NULL) + theme_report()
}
rep_fig_annual_pi <- function(R) {
  a <- R$annual_pi; if (is.null(a) || nrow(a) < 2) return(NULL); mk <- mann_kendall(a$PI, a$Year)
  ggplot(a, aes(Year, PI)) + geom_ribbon(aes(ymin = PI_lower, ymax = PI_upper), fill = "#58b6d0", alpha = 0.3) +
    geom_line(colour = "#0b2a44", linewidth = 1) + geom_point(aes(size = n), colour = "#0b2a44") +
    geom_abline(intercept = mk$intercept, slope = mk$sen, linetype = "dashed", colour = "#e07a00") +
    geom_hline(yintercept = R$res$p, linetype = "dotted") + scale_size(range = c(1.5, 4), guide = "none") +
    coord_cartesian(ylim = c(0, 1)) + labs(title = "Annual PI with 95% Wilson CI", subtitle = sprintf("Sen slope %+.4f / yr, Mann-Kendall p %s", mk$sen, fmt_p(mk$p))) + theme_report()
}
rep_fig_station_pi <- function(R) {
  s <- R$station_pi; if (is.null(s) || !nrow(s)) return(NULL)
  s$Station <- stats::reorder(s$Station, s$PI)
  ggplot(s, aes(PI, Station, colour = Status)) + geom_errorbarh(aes(xmin = PI_lower, xmax = PI_upper), height = 0.25) + geom_point(size = 3) +
    geom_vline(xintercept = R$res$PI, linetype = "dashed") + scale_colour_manual(values = PI_STATUS_COLOURS) +
    labs(title = "PI by station (95% Wilson CI)", y = NULL) + theme_report()
}
rep_fig_eqr_boot <- function(R) {
  a <- R$eqr$assess; if (is.null(a)) return(NULL)
  b <- sort(c(0, R$eqr$bounds, max(1.2, max(a$boot)))); cls <- c("Bad", "Poor", "Moderate", "Good", "High")
  bands <- data.frame(xmin = b[-length(b)], xmax = b[-1], Class = cls)
  ggplot() + geom_rect(data = bands, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = Class), alpha = 0.18) +
    geom_histogram(aes(x = a$boot), bins = 50, fill = "#0f6c8c", colour = "white") +
    geom_vline(xintercept = a$ci, linetype = "dashed") + geom_vline(xintercept = a$eqr, colour = "#e07a00", linewidth = 1.2) +
    scale_fill_manual(values = EQR_CLASS_COLOURS) + coord_cartesian(xlim = range(c(a$boot, a$ci)) + c(-0.05, 0.05)) +
    labs(title = sprintf("%s EQR = %.3f (95%% CI %.3f-%.3f): %s", if (a$mode == "standard") "Standard" else "Bi-directional", a$eqr, a$ci[1], a$ci[2], a$class),
         x = "EQR (bootstrap draws)", y = "Count", fill = NULL) + theme_report()
}
rep_fig_eqr_station <- function(R) {
  s <- R$eqr$station; if (is.null(s) || !nrow(s)) return(NULL); s$Station <- stats::reorder(s$Station, s$EQR)
  ggplot(s, aes(EQR, Station, colour = Class)) + geom_errorbarh(aes(xmin = EQR_lower, xmax = EQR_upper), height = 0.25) + geom_point(size = 3) +
    scale_colour_manual(values = EQR_CLASS_COLOURS) + geom_vline(xintercept = R$eqr$bounds, linetype = "dotted", colour = "grey50") +
    labs(title = "EQR by station (95% bootstrap CI)", y = NULL) + theme_report()
}
rep_fig_map <- function(R) {
  d <- R$stations; if (is.null(d)) return(NULL); d <- d[is.finite(d$latitude) & is.finite(d$longitude), ]; if (!nrow(d)) return(NULL)
  ggplot(d, aes(longitude, latitude)) + geom_point(aes(fill = PI, size = n), shape = 21, colour = "grey20") +
    geom_text(aes(label = Station), vjust = -1.1, size = 3) + scale_fill_viridis_c(limits = c(0, 1)) + scale_size(range = c(3, 9)) +
    coord_quickmap() + labs(title = "Station PI", x = "Longitude", y = "Latitude") + theme_report()
}
rep_fig_importance <- function(R) {
  m <- R$ml; if (is.null(m)) return(NULL); im <- m$importance; im$Driver <- stats::reorder(im$Driver, im$Importance)
  ggplot(im, aes(Importance, Driver, fill = Effect)) + geom_col() +
    scale_fill_manual(values = c(Positive = "#12a37a", Negative = "#d7263d", `Weak / non-monotonic` = "grey60")) +
    labs(title = sprintf("Driver importance (%s)", m$model), x = "Relative permutation importance (%)", y = NULL, fill = NULL) + theme_report()
}

exec_summary_md <- function(R) {
  L <- character(0); add <- function(...) L <<- c(L, paste0(...))
  if (is.null(R$res)) return("*No analysis has been run yet.*")
  r <- R$res
  add(sprintf("- **Plankton Index:** PI = **%.3f** (95%% CI %.3f-%.3f), status **%s**; %d of %d Test observations lie inside the reference envelope (expected proportion p = %.2f; binomial p %s).",
              r$PI, r$ci[1], r$ci[2], pi_status(r$PI), r$k, r$n, r$p, fmt_p(r$binom_p)))
  add(sprintf("- **Reference conditions:** %s (%d reference samples); parameters %s.", r$ref_label, r$n_ref, paste(c(r$param1, r$param2, if (nzchar(r$param3)) r$param3), collapse = ", ")))
  if (!is.null(R$annual_pi) && nrow(R$annual_pi) >= 4) {
    mk <- mann_kendall(R$annual_pi$PI, R$annual_pi$Year)
    add(sprintf("- **PI trend:** %s (Sen slope %+.4f per year, Mann-Kendall p %s).", tolower(mk$trend), mk$sen, fmt_p(mk$p)))
  }
  if (!is.null(R$station_pi) && nrow(R$station_pi) > 1)
    add(sprintf("- **Stations:** PI ranges from %.3f (%s) to %.3f (%s).", min(R$station_pi$PI), R$station_pi$Station[which.min(R$station_pi$PI)],
                max(R$station_pi$PI), R$station_pi$Station[which.max(R$station_pi$PI)]))
  if (!is.null(R$eqr$assess)) {
    a <- R$eqr$assess
    add(sprintf("- **%s EQR** (%s): **%.3f** (95%% CI %.3f-%.3f) - **%s** status with %.0f%% class confidence; Test value %s (%+.1f%%).",
                if (a$mode == "standard") "Standard" else "Bi-directional", R$eqr$label, a$eqr, a$ci[1], a$ci[2], a$class, 100 * a$confidence, tolower(a$direction), a$deviation_pct))
    if (!is.null(R$eqr$station) && nrow(R$eqr$station)) {
      bad <- R$eqr$station$Station[R$eqr$station$EQR < sort(R$eqr$bounds, TRUE)[2]]
      add(sprintf("- **Stations below Good status (EQR):** %s.", if (length(bad)) paste(bad, collapse = ", ") else "none"))
    }
  }
  if (!is.null(R$stations) && any(is.finite(R$stations$agreement))) {
    ag <- mean(R$stations$agreement >= 0.75, na.rm = TRUE)
    add(sprintf("- **PI-EQR agreement:** the two indices place %.0f%% of stations in equivalent or adjacent status classes.", 100 * ag))
  }
  if (!is.null(R$ml)) add(sprintf("- **Drivers (%s, %s):** most influential - %s.", R$ml$model,
                                  if (R$ml$performance$type == "regression") sprintf("CV R2 = %.2f", R$ml$performance$R2) else sprintf("CV AUC = %.2f", R$ml$performance$AUC),
                                  paste(sprintf("%s (%s)", utils::head(R$ml$importance$Driver, 3), tolower(utils::head(R$ml$importance$Effect, 3))), collapse = ", ")))
  L
}

methods_md <- function() c(
  "**Plankton Index (PI).** Two (optionally three) indicator parameters are log-transformed, log(x + c). A reference envelope is constructed from the reference-period observations (convex hull; optionally chi-square expanded or peeled to contain proportion p of the reference points). PI is the proportion of Test observations inside the envelope; Wilson score intervals quantify uncertainty and an exact binomial test compares PI with p (Tett et al. 2008; Bedford et al. 2018; McQuatters-Gollop et al. 2019).",
  "**Station and temporal PI.** Because PI is computed per observation, PI for any station, year, season or month is the share of that subset inside the envelope, with its own Wilson interval. Trends use the Mann-Kendall test with tie correction and Sen's slope with its 95% interval; change-points use the Pettitt test; monthly series are decomposed with robust STL.",
  "**Standard EQR** = observed / reference value of an indicator for which more is better (e.g. diversity), optionally capped at 1. **Bi-directional EQR** penalises departures in either direction: 1 - min(|obs - ref| / ref / d, 1), or, distribution-based, 1 - |2F - 1| with F the empirical reference CDF. Uncertainty is quantified by bootstrap resampling of reference and test samples; class-membership probability is the share of bootstrap draws per status class.",
  "**Data quality.** Robust summaries (median, MAD, IQR, skewness); outliers by Tukey fences (raw or log scale), Hampel identifier, z-scores or robust Mahalanobis distance (MCD). Treatments (winsorising, removal, median or NA replacement) act on a reversible working copy and are logged.",
  "**Advanced analytics.** Cliff's delta with BH-adjusted Wilcoxon tests; PCA with a permutation test on centroid distance; Bray-Curtis PCoA with ANOSIM; k-means clustering with silhouette selection; rank correlations.",
  "**Spatial statistics.** Moran's I with inverse-distance weights and permutation inference; Getis-Ord Gi* hot-spot statistics; inverse-distance-weighted interpolation for display only.",
  "**Robust trend inference (v4.1).** Mann-Kendall p-values are corrected for serial correlation with the Hamed & Rao (1998) variance-inflation method; monthly series are also tested with the Seasonal Kendall test (Hirsch et al. 1982); p-values across stations or seasons are Benjamini-Hochberg adjusted.",
  "**Sampling-design checks (v4.1).** Seasonal coverage of Reference and Test data is compared with a chi-square test (Cramer's V); a season-adjusted PI re-weights Test observations to the reference seasonal mix (Wilson interval on the effective sample size). Reference-period stability is tested with Mann-Kendall on annual medians, and the minimum detectable PI (80% power, alpha 0.05) is reported to support monitoring design.",
  "**Data import (v4.1).** File formats are identified from file content; encodings (UTF-8, Latin-1, UTF-16), delimiters, decimal commas, detection-limit values, title rows and long-format tables are handled automatically and every change is logged in the import report.",
  "**Driver analysis.** Random Forest (Breiman 2001) or GAM (Wood 2017) relating PI or EQR to environmental variables at sample, station-year or year level; k-fold cross-validated skill; model-agnostic permutation importance; partial dependence; Spearman direction of effect.")
caveats_md <- function() c(
  "The convex-hull envelope (v3 default) contains 100% of reference points, so PI = p is not the null expectation; only hull peeling makes p the true coverage. Report the construction used.",
  "Bootstrap and Wilson intervals assume independent observations; repeated samples at a station are not independent - compare with the station-block bootstrap in PI Diagnostics.",
  "Reference periods should represent minimally disturbed conditions; long-term climate change shifts baselines.",
  "Seasonal sampling differences between Reference and Test data can bias PI and EQR - check sampling coverage.",
  "EQR class boundaries are context-dependent and should be inter-calibrated for the water type assessed.",
  "Driver analyses are correlative and limited to supplied variables; IDW surfaces are interpolations, not observations.")

build_report_rmd <- function(R, sections, figs, tabs, title, author, org, notes, fmt) {
  out <- switch(fmt, html = "html_document:\n    toc: true\n    toc_float: true\n    theme: flatly\n    self_contained: true",
                docx = "word_document:\n    toc: true", pdf = "pdf_document:\n    toc: true")
  y <- c("---", sprintf("title: \"%s\"", gsub('"', "'", title)),
         if (nzchar(author)) sprintf("author: \"%s%s\"", gsub('"', "'", author), if (nzchar(org)) paste0(" - ", gsub('"', "'", org)) else ""),
         sprintf("date: \"%s\"", format(Sys.Date(), "%d %B %Y")), "output:", paste0("  ", out), "---", "",
         "```{r setup, include=FALSE}", "knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE, fig.width = 8.5, fig.height = 4.8, dpi = 150)", "```", "")
  ch <- function(code) c("```{r}", code, "```", "")
  b <- character(0); add <- function(...) b <<- c(b, ...)
  if ("exec" %in% sections) {
    add("# Executive summary", "", exec_summary_md(R), "", if (nzchar(notes)) c("**Notes:** ", notes, "") else NULL)
    if (!is.null(R$insights) && nrow(R$insights)) add("## Key findings (insight engine)", "",
      sprintf("- **[%s] %s.** %s", toupper(R$insights$level), R$insights$title, gsub("<[^>]+>", "", R$insights$text)), "")
  }
  if ("data" %in% sections) {
    add("# Data and quality control", "", sprintf("Reference data: %s rows; Test data: %s rows.", R$n_ref_rows, R$n_test_rows), "")
    if (length(R$ql_log)) add("**Data-handling log**", "", paste("-", R$ql_log), "")
    if (tabs && !is.null(R$summary_test)) add(ch("knitr::kable(utils::head(R$summary_test[, c('Variable','N','Median','MAD','Skewness','Outliers %')], 25), caption = 'Robust summary - Test data')"))
  }
  if ("adv" %in% sections && !is.null(R$shift)) {
    add("# Advanced analytics", "", "Distribution shifts between Test and Reference (Cliff's delta, BH-adjusted Wilcoxon).", "")
    if (tabs) add(ch("knitr::kable(R$shift[, c('Variable','Change_pct','Cliffs_delta','Effect','Wilcoxon_p_adj','Direction')], digits = 3)"))
    if (!is.null(R$pca)) add(sprintf("PCA: PC1-PC2 explain %.1f%% of variance; Reference-Test centroid separation permutation p = %s.", 100 * sum(R$pca$var_exp[1:2]), fmt_p(R$pca$perm_p)), "")
  }
  if ("pi" %in% sections && !is.null(R$res)) {
    add("# Plankton Index (PI-EI)", "")
    if (figs) add(ch("print(rep_fig_envelope(R))"), ch("f <- rep_fig_annual_pi(R); if (!is.null(f)) print(f)"), ch("f <- rep_fig_station_pi(R); if (!is.null(f)) print(f)"))
    if (tabs && !is.null(R$pi_trend)) add(ch("knitr::kable(R$pi_trend, digits = 4, caption = 'PI trend statistics')"))
    if (tabs && !is.null(R$station_pi)) add(ch("knitr::kable(R$station_pi[, c('Station','n','PI','PI_lower','PI_upper','Status')], digits = 3, caption = 'PI by station')"))
  }
  if ("eqr" %in% sections && !is.null(R$eqr$assess)) {
    a <- R$eqr$assess
    add("# Ecological Quality Ratio (EQR)", "", sprintf("Concept: **%s EQR**; indicator: %s; statistic: %s.", if (a$mode == "standard") "Standard" else "Bi-directional", R$eqr$label, R$eqr$stat), "")
    if (figs) add(ch("print(rep_fig_eqr_boot(R))"), ch("f <- rep_fig_eqr_station(R); if (!is.null(f)) print(f)"))
    if (tabs && !is.null(R$eqr$station)) add(ch("knitr::kable(R$eqr$station[, c('Station','n','EQR','EQR_lower','EQR_upper','Class','Confidence')], digits = 3, caption = 'EQR by station')"))
  }
  if ("spatial" %in% sections && !is.null(R$stations)) {
    add("# Spatial results", "")
    if (!is.null(R$moran) && is.finite(R$moran$I)) add(sprintf("Moran's I for station PI = %.3f (p %s).", R$moran$I, fmt_p(R$moran$p)), "")
    if (figs) add(ch("f <- rep_fig_map(R); if (!is.null(f)) print(f)"))
    if (tabs) add(ch("knitr::kable(R$stations[, intersect(c('Station','n','PI','Status','EQR','Class','agreement','latitude','longitude'), names(R$stations))], digits = 3)"))
  }
  if ("env" %in% sections && (!is.null(R$env_site) || !is.null(R$ml))) {
    add("# Environment and drivers", "")
    if (tabs && !is.null(R$env_site) && nrow(R$env_site)) add(ch("knitr::kable(R$env_site[, c('Variable','Change_pct','Cliffs_delta','Effect','Wilcoxon_p_adj')], digits = 3, caption = 'Test vs Reference site conditions')"))
    if (!is.null(R$ml)) {
      add(sprintf("Driver model: %s (%s level), cross-validated %s.", R$ml$model, R$ml$level,
                  if (R$ml$performance$type == "regression") sprintf("R2 = %.2f", R$ml$performance$R2) else sprintf("AUC = %.2f", R$ml$performance$AUC)), "")
      if (figs) add(ch("print(rep_fig_importance(R))"))
    }
  }
  if ("policy" %in% sections && !is.null(R$policy)) {
    add("# Policy and management recommendations", "", R$policy$framework, "", sprintf("Evidence confidence: **%s**.", R$policy$confidence), "")
    for (rr in R$policy$recommendations) add(sprintf("## %s - %s", rr$driver, rr$pressure), "", paste("-", rr$measures), "")
  }
  if ("methods" %in% sections) add("# Methods", "", paste0(methods_md(), "\n"), "")
  if ("caveats" %in% sections) add("# Caveats and limitations", "", paste("-", caveats_md()), "")
  add("", "---", sprintf("*Generated by the PI-EI Platform v4.0 on %s.*", format(Sys.time(), "%Y-%m-%d %H:%M")))
  c(y, b)
}

# Fallback report without pandoc: self-contained HTML with embedded PNGs
build_fallback_html <- function(R, title, sections, figs) {
  img <- function(g) {
    if (is.null(g)) return(NULL); f <- tempfile(fileext = ".png"); ggsave(f, g, width = 8.5, height = 4.8, dpi = 120)
    tags$img(src = paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(f, "raw", file.info(f)$size))), style = "max-width:100%;")
  }
  md <- function(x) HTML(shiny::markdown(paste(x, collapse = "\n")))
  body <- tagList(
    tags$h1(title), tags$p(format(Sys.time(), "%d %B %Y")),
    if ("exec" %in% sections) tagList(tags$h2("Executive summary"), md(exec_summary_md(R))),
    if ("pi" %in% sections && figs && !is.null(R$res)) tagList(tags$h2("Plankton Index"), img(rep_fig_envelope(R)), img(rep_fig_annual_pi(R)), img(rep_fig_station_pi(R))),
    if ("eqr" %in% sections && figs && !is.null(R$eqr$assess)) tagList(tags$h2("EQR"), img(rep_fig_eqr_boot(R)), img(rep_fig_eqr_station(R))),
    if ("spatial" %in% sections && figs) tagList(tags$h2("Spatial"), img(rep_fig_map(R))),
    if ("env" %in% sections && figs && !is.null(R$ml)) tagList(tags$h2("Drivers"), img(rep_fig_importance(R))),
    if ("methods" %in% sections) tagList(tags$h2("Methods"), md(methods_md())),
    if ("caveats" %in% sections) tagList(tags$h2("Caveats"), md(paste("-", caveats_md()))))
  as.character(tags$html(tags$head(tags$meta(charset = "utf-8"), tags$title(title),
                                   tags$style("body{font-family:Segoe UI,Arial;max-width:960px;margin:2rem auto;color:#0b2a44;line-height:1.5} h1,h2{color:#0f6c8c}")),
                         tags$body(body)))
}

server_report <- function(input, output, session, rv, S) {

  collect <- function() {
    R <- list(res = rv$res, eqr = rv$eqr, ml = rv$ml, ql_log = rv$ql_log,
              n_ref_rows = if (is.null(rv$ref)) 0 else nrow(rv$ref), n_test_rows = if (is.null(rv$test)) 0 else nrow(rv$test))
    if (!is.null(rv$res)) {
      R$annual_pi <- tryCatch(S$annual_pi(), error = function(e) NULL)
      R$station_pi <- tryCatch(S$station_pi(), error = function(e) NULL)
      R$stations <- tryCatch(S$stations(), error = function(e) NULL)
      R$pi_trend <- if (!is.null(R$annual_pi)) trend_table(R$annual_pi, "PI", "Year") else NULL
      if (!is.null(R$stations) && sum(is.finite(R$stations$latitude)) >= 5)
        R$moran <- morans_i(R$stations$PI, R$stations$latitude, R$stations$longitude, nperm = 199)
    }
    if (!is.null(rv$test)) R$summary_test <- robust_summary(rv$test, numeric_vars(rv$test))
    if (!is.null(rv$ref) && !is.null(rv$test)) {
      v <- tryCatch(S$common_numeric(), error = function(e) character(0))
      if (length(v) >= 2) {
        rs <- tryCatch(S$ref_period_data(), error = function(e) rv$ref)
        R$shift <- compare_groups(rs, rv$test, v); R$pca <- tryCatch(pca_ref_test(rs, rv$test, v, nperm = 199), error = function(e) NULL)
        ev <- if (length(input$env_vars)) input$env_vars else guess_env_vars(v)
        if (length(ev)) R$env_site <- compare_groups(rs, rv$test, ev)
      }
    }
    R$insights <- tryCatch(S$insights(), error = function(e) NULL)
    if (!is.null(rv$ml)) R$policy <- tryCatch(policy_recommendations(rv$ml$importance, R$env_site, input$policy_region %||% "eu", rv$ml$performance), error = function(e) NULL)
    R
  }

  output$report_preview <- renderUI({
    R <- list(res = rv$res, eqr = rv$eqr, ml = rv$ml)
    if (!is.null(rv$res)) { R$annual_pi <- S$annual_pi(); R$station_pi <- S$station_pi(); R$stations <- S$stations() }
    div(style = "font-size:.92rem;", HTML(shiny::markdown(paste(exec_summary_md(R), collapse = "\n"))))
  })

  latex_ok <- function() nzchar(Sys.which("pdflatex")) || nzchar(Sys.which("xelatex")) || (has_pkg("tinytex") && tinytex::is_tinytex())
  report_ext <- function() {
    f <- input$rep_format %||% "html"
    if (f == "pdf" && !latex_ok()) return("html")
    if (f != "html" && !(has_pkg("rmarkdown") && rmarkdown::pandoc_available())) return("html")
    f
  }
  output$dl_report <- downloadHandler(
    filename = function() paste0("PI-EI_report_", format(Sys.time(), "%Y%m%d_%H%M"), ".", report_ext()),
    content = function(file) {
      fmt <- report_ext()
      if (fmt != (input$rep_format %||% "html")) showNotification("Requested format needs pandoc / LaTeX, which were not found - an HTML report was produced instead.", type = "warning", duration = 8)
      withProgress(message = "Building report", value = 0.2, {
        R <- collect(); incProgress(0.3)
        rendered <- FALSE
        if (has_pkg("rmarkdown") && has_pkg("knitr") && rmarkdown::pandoc_available()) {
          td <- tempfile("pireport"); dir.create(td); rmd <- file.path(td, "report.Rmd")
          writeLines(build_report_rmd(R, input$rep_sections, isTRUE(input$rep_figs), isTRUE(input$rep_tables), input$rep_title %||% "PI-EI report",
                                      input$rep_author %||% "", input$rep_org %||% "", input$rep_notes %||% "", fmt), rmd)
          env <- new.env(parent = globalenv()); env$R <- R
          out <- tryCatch(rmarkdown::render(rmd, output_dir = td, envir = env, quiet = TRUE), error = function(e) { message("Report render error: ", conditionMessage(e)); NULL })
          if (!is.null(out) && file.exists(out)) { file.copy(out, file, overwrite = TRUE); rendered <- TRUE }
        }
        if (!rendered) writeLines(build_fallback_html(R, input$rep_title %||% "PI-EI report", input$rep_sections, isTRUE(input$rep_figs)), file)
        incProgress(0.5)
      })
    })

  # ---------------------------------------------------------- data exports
  output$dl_excel <- downloadHandler(
    filename = function() paste0("PI-EI_results_", Sys.Date(), if (has_pkg("openxlsx")) ".xlsx" else ".csv"),
    content = function(file) {
      R <- collect()
      sheets <- list(
        Summary = data.frame(Item = c("PI", "PI lower", "PI upper", "Inside", "Valid n", "Envelope p", "Reference period", "EQR concept", "EQR", "EQR lower", "EQR upper", "EQR class", "Class confidence"),
                             Value = c(fmt(R$res$PI, 4), fmt(R$res$ci[1], 4), fmt(R$res$ci[2], 4), R$res$k %||% NA, R$res$n %||% NA, R$res$p %||% NA, R$res$ref_label %||% NA,
                                       R$eqr$mode %||% NA, fmt(R$eqr$assess$eqr, 4), fmt(R$eqr$assess$ci[1], 4), fmt(R$eqr$assess$ci[2], 4), R$eqr$assess$class %||% NA, fmt(R$eqr$assess$confidence, 3))),
        PI_points = R$res$points, Station_PI = R$station_pi, Annual_PI = R$annual_pi, Station_Year_PI = tryCatch(S$station_year_pi(), error = function(e) NULL),
        Stations_combined = R$stations, EQR_samples = R$eqr$samples, EQR_station = R$eqr$station, EQR_annual = R$eqr$annual, EQR_station_year = R$eqr$station_year,
        Shift_tests = R$shift, Env_site = R$env_site, ML_importance = R$ml$importance,
        QA_log = if (length(R$ql_log)) data.frame(Log = R$ql_log) else NULL, Robust_summary_test = R$summary_test)
      sheets <- Filter(function(x) !is.null(x) && is.data.frame(x) && nrow(x) > 0, sheets)
      if (has_pkg("openxlsx")) {
        wb <- openxlsx::createWorkbook()
        hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#0f6c8c", fontColour = "#ffffff")
        for (nm in names(sheets)) {
          d <- sheets[[nm]]; d[] <- lapply(d, function(z) if (is.factor(z)) as.character(z) else z)
          openxlsx::addWorksheet(wb, nm); openxlsx::writeData(wb, nm, d, headerStyle = hs); openxlsx::freezePane(wb, nm, firstRow = TRUE)
          openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(d)), widths = "auto")
        }
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
      } else utils::write.csv(sheets$Stations_combined %||% sheets$Summary, file, row.names = FALSE)
    })
  csv_dl <- function(getter, stem) downloadHandler(function() paste0(stem, "_", Sys.Date(), ".csv"),
                                                   function(file) { d <- getter(); if (is.null(d)) d <- data.frame(Message = "Not available"); utils::write.csv(d, file, row.names = FALSE) })
  output$dl_points <- csv_dl(function() rv$res$points, "PI-EI_point_results")
  output$dl_station_pi <- csv_dl(function() tryCatch(S$station_pi(), error = function(e) NULL), "PI-EI_station_PI")
  output$dl_station_eqr <- csv_dl(function() rv$eqr$station, "PI-EI_station_EQR")
  output$dl_clean_ref <- csv_dl(function() rv$ref[, setdiff(names(rv$ref), ".row_id")], "PI-EI_reference_working")
  output$dl_clean_test <- csv_dl(function() rv$test[, setdiff(names(rv$test), ".row_id")], "PI-EI_test_working")

  # ---------------------------------------------------------- help pages
  output$help_methods <- renderUI({
    tagList(h3("Methods"), HTML(shiny::markdown(paste(methods_md(), collapse = "\n\n"))),
            h4("Quick guide"),
            tags$ol(tags$li("Upload Reference and Test data (or load the demo). Context columns are detected automatically: Station, Date / Year / Month, latitude / longitude."),
                    tags$li("Inspect Data Overview; detect and, if justified, treat outliers in Quality & Outliers (reversible)."),
                    tags$li("Define the reference period - slider, typed years, any set of individual years, or a date window."),
                    tags$li("Choose Parameters 1 and 2 (and optionally 3) and press Run analysis."),
                    tags$li("In EQR Assessment choose Standard or Bi-directional EQR (a recommendation is shown for each metric), optionally build an indicator ratio, then Compute."),
                    tags$li("Explore maps and animations in Spatial Analysis; test drivers in Environment & Drivers; download a report in Reports & Export.")),
            h4("Key references"),
            tags$ul(tags$li("Tett P. et al. (2008) Use of a Phytoplankton Community Index to assess the health of coastal waters. ICES J. Mar. Sci. 65: 1475-1482."),
                    tags$li("Bedford J. et al. (2018) Lifeform indicators reveal large-scale shifts in plankton across the North-West European shelf. Global Change Biology 24: 3460-3473."),
                    tags$li("McQuatters-Gollop A. et al. (2019) Plankton lifeforms as a biodiversity indicator for regional-scale assessment of pelagic habitats for policy. Ecological Indicators 101: 913-925."),
                    tags$li("Mann H.B. (1945); Kendall M.G. (1975); Sen P.K. (1968) - trend tests. Pettitt A.N. (1979) - change-point test."),
                    tags$li("Breiman L. (2001) Random Forests. Machine Learning 45: 5-32. Wood S.N. (2017) Generalized Additive Models, 2nd ed."),
                    tags$li("Directive 2000/60/EC (WFD); Directive 2008/56/EC (MSFD).")))
  })
  output$help_caveats <- renderUI({
    tagList(h3("Caveats & limitations"), tags$ul(lapply(caveats_md(), tags$li)),
            h4("How to address them"),
            tags$ul(tags$li("Use hull peeling when you want PI = p to be the null expectation, and report the envelope construction."),
                    tags$li("Report station-level results and the station-block bootstrap alongside pooled values."),
                    tags$li("Match seasonal coverage of Reference and Test data, or analyse seasons separately (Trend Analysis -> Seasonal)."),
                    tags$li("Report EQR with its interval and class probabilities; choose the EQR concept that matches the indicator's logic."),
                    tags$li("Validate driver hypotheses with independent data or experiments before management decisions.")))
  })
}

#############################################################################
#  SERVER ASSEMBLY
#############################################################################
server <- function(input, output, session) {
  rv <- reactiveValues(ref_raw = NULL, test_raw = NULL, ref = NULL, test = NULL, ref_name = NULL, test_name = NULL,
                       res = NULL, eqr = NULL, ml = NULL, ratio_spec = NULL, ql_log = character(0),
                       env_ref_up = NULL, env_test_up = NULL, ol_before = NULL,
                       demo_ref = FALSE, demo_test = FALSE, imp_ref = NULL, imp_test = NULL, pair_tab = NULL)
  S <- new.env()
  server_core(input, output, session, rv, S)
  server_data(input, output, session, rv, S)
  server_pi(input, output, session, rv, S)
  server_plus(input, output, session, rv, S)
  server_eqr(input, output, session, rv, S)
  server_spatial(input, output, session, rv, S)
  server_env(input, output, session, rv, S)
  server_report(input, output, session, rv, S)
  session$onSessionEnded(function() gc())
}

shinyApp(ui = ui, server = server)
