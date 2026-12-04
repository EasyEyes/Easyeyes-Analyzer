# Run: Rscript tests/unmetNeedsExplanations.test.R
#
# EasyEyes writes `unmetNeeds` as glossary-STYLE tokens. Three of them do not
# exist under that exact name in the Parameter Glossary, so the synced
# name->explanation map cannot resolve them by direct lookup:
#
#   _needScreenWidthDeg / _needScreenHeightDeg
#     the glossary parameters are the per-block `needScreenWidthDeg` /
#     `needScreenHeightDeg` (no leading underscore), while the result token
#     carries the `_need` prefix used by every other unmet need.
#   _needSoundOutputSelectability
#     a synthetic result token for "browser lacks enumerateDevices/setSinkId";
#     there is no glossary parameter of that name.
#
# Without a resolution these needs render in the summary table with no hover
# explanation, which is exactly the case where a scientist needs one.

source("R/report/unmet_needs_explanations.R")

tmp <- tempfile(fileext = ".csv")
writeLines(
  c(
    "_s,explanation",
    ',"_about description"',
    "_needWebGL,WebGL explanation",
    "_needSoundOutput,Sound output explanation",
    "needScreenWidthDeg,Screen width explanation",
    "needScreenHeightDeg,\"Screen height explanation, with comma\"",
    "_screenColorSpace,Color space explanation",
    "_screenFloat16Bool,Float16 explanation",
    "_calibrateDistanceAllowExternalCameraBool,External camera explanation"
  ),
  tmp
)

explanations <- load_unmet_needs_explanations(tmp)

stopifnot(
  # Plain _need* keys keep resolving exactly as before.
  identical(explanations[["_needWebGL"]], "WebGL explanation"),
  identical(explanations[["_needSoundOutput"]], "Sound output explanation"),
  # Non-need glossary rows are not surfaced as unmet needs.
  is.null(explanations[["_about"]]),
  # Result tokens resolve to their glossary explanation.
  identical(explanations[["_needScreenWidthDeg"]], "Screen width explanation"),
  identical(
    explanations[["_needScreenHeightDeg"]],
    "Screen height explanation, with comma"
  ),
  # The synthetic selectability token resolves to the sound-output need it
  # reports on, rather than being silently dropped.
  identical(
    explanations[["_needSoundOutputSelectability"]],
    "Sound output explanation"
  ),
  # Three real unmet needs are glossary parameters whose names simply do not
  # start with `_need`. They are still unmet needs and must resolve too.
  identical(explanations[["_screenColorSpace"]], "Color space explanation"),
  identical(explanations[["_screenFloat16Bool"]], "Float16 explanation"),
  identical(
    explanations[["_calibrateDistanceAllowExternalCameraBool"]],
    "External camera explanation"
  )
)

# --- Missing file or empty map: aliasing must not invent entries.
stopifnot(identical(load_unmet_needs_explanations(tempfile()), list()))
empty <- tempfile(fileext = ".csv")
writeLines(c("_s,explanation", "_needWebGL,WebGL explanation"), empty)
empty_map <- load_unmet_needs_explanations(empty)
stopifnot(
  identical(empty_map[["_needWebGL"]], "WebGL explanation"),
  is.null(empty_map[["_needScreenWidthDeg"]]),
  is.null(empty_map[["_needSoundOutputSelectability"]])
)

unlink(c(tmp, empty))
cat("unmetNeedsExplanations tests passed\n")
