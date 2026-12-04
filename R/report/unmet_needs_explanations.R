# unmetNeeds → explanation map from the Parameter Glossary Google Sheet.
# Source sheet: https://docs.google.com/spreadsheets/d/1x65NjykMm-XUOz98Eu_oo6ON2xspm_h0Q0M2u6UGtug
# Tab gid=1287694458 (_s, EXPLANATION)
# Kept in sync by .github/workflows/sync-error-explanations.yml

UNMET_NEEDS_EXPLANATIONS_PATH <- "data/unmet_needs_explanations.csv"

# EasyEyes writes unmetNeeds as glossary-STYLE tokens. Two things break a
# direct name lookup against the Parameter Glossary, so resolve explicitly:
#
# 1. Membership. Not every unmet need starts with `_need`: `_screenColorSpace`,
#    `_screenFloat16Bool` and `_calibrateDistanceAllowExternalCameraBool` are
#    real unmet needs under their plain glossary names. Decide membership by
#    the tokens EasyEyes actually writes, not by a prefix.
# 2. Aliases. Some tokens have no glossary row of that exact name and must be
#    mapped to the `_s` key that explains them.
#
# Keep this the single source of truth: the sync workflow copies rows that exist
# in the Parameter Glossary, and this map mirrors runtime's DEVICE_NEEDS.
UNMET_NEEDS_TOKENS <- c(
  "_needBrowser", "_needBrowserVersionMinimum", "_needOperatingSystem",
  "_needDeviceType", "_needProcessorCoresMinimum",
  "_needSoundOutputSelectability", "_needMemoryGB",
  "_calibrateDistanceAllowExternalCameraBool",
  "_needScreenWidthDeg", "_needScreenHeightDeg",
  "_screenColorSpace", "_screenFloat16Bool",
  "_needWebGL", "_needSoundOutput"
)

# token EasyEyes writes -> glossary `_s` key that explains it
UNMET_NEEDS_ALIASES <- c(
  # Per-block screen parameters carry no `_need` prefix in the glossary.
  `_needScreenWidthDeg` = "needScreenWidthDeg",
  `_needScreenHeightDeg` = "needScreenHeightDeg",
  # Synthetic token: the browser lacks enumerateDevices/setSinkId, the
  # device-selection capability that _needSoundOutput depends on.
  `_needSoundOutputSelectability` = "_needSoundOutput"
)

load_unmet_needs_explanations <- function(path = UNMET_NEEDS_EXPLANATIONS_PATH) {
  if (!file.exists(path)) {
    return(list())
  }
  df <- tryCatch(
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(df) || nrow(df) == 0) {
    return(list())
  }
  # Accept either "_s" or "name", and "explanation" / "EXPLANATION"
  names_lower <- tolower(names(df))
  name_col <- if ("_s" %in% names(df)) {
    "_s"
  } else if ("name" %in% names_lower) {
    names(df)[match("name", names_lower)]
  } else {
    return(list())
  }
  expl_col <- if ("explanation" %in% names_lower) {
    names(df)[match("explanation", names_lower)]
  } else {
    return(list())
  }

  key <- trimws(as.character(df[[name_col]]))
  expl <- as.character(df[[expl_col]])
  keep <- !is.na(key) & key != "" & !startsWith(key, "__") &
    !is.na(expl) & expl != ""
  # Keep every real glossary row for alias resolution; expose only the tokens
  # EasyEyes actually writes to unmetNeeds.
  key <- key[keep]
  expl <- expl[keep]
  if (length(key) == 0) {
    return(list())
  }
  by_key <- stats::setNames(as.list(expl), key)
  resolved <- list()
  alias_index <- match(UNMET_NEEDS_TOKENS, names(UNMET_NEEDS_ALIASES))
  for (i in seq_along(UNMET_NEEDS_TOKENS)) {
    token <- UNMET_NEEDS_TOKENS[[i]]
    # match() yields NA for a token with no alias (absent-name [[ ]] errors).
    source_key <- if (is.na(alias_index[[i]])) token else UNMET_NEEDS_ALIASES[[alias_index[[i]]]]
    if (!is.null(by_key[[source_key]])) {
      resolved[[token]] <- by_key[[source_key]]
    }
  }
  resolved
}

unmet_needs_explanations_json <- function(path = UNMET_NEEDS_EXPLANATIONS_PATH) {
  jsonlite::toJSON(load_unmet_needs_explanations(path), auto_unbox = TRUE, null = "null")
}
