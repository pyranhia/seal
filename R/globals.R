# =============================================================================
# globals.R: column names used inside dplyr verbs
# =============================================================================
# In filter(bb_right <= bb_left), dplyr looks for bb_left among the COLUMNS of
# the table (data masking). R CMD check reads the code without running it: it
# finds no object called bb_left and reports an "undefined global variable".
# Declaring the column names here tells check that they are known.
# When a new function uses a new column, add its name here (check() will
# list it in a NOTE otherwise).
# fmt: skip
#' @importFrom utils globalVariables
globalVariables(c(
  "attr_start", "attributes", "bb_bottom", "bb_left", "bb_right", "bb_top", "cluster_id", "cluster_rank",
  "combination", "confidence", "csv", "date",
  "field", "fields_text", "folder", "frame_id", "group", "id_form", "image_id", "imposed", "is_blank",
  "is_comment", "items", "k", "label", "length_cm", "list_path", "list_truth", "level", "line", "md5", "metadata", "n", "name",
  "n_detections", "n_fields", "n_images", "n_pairs", "n_sides", "n_test", "n_units", "n_val",
  "n_species", "n_stamps", "path", "places", "position", "rest", "rule", "score", "side",
  "sides", "species",
  "species_list", "step", "stratum", "text", "time_us", "timestamp_us", "track_id", "truth", "unit",
  "valid_count", "value", "video", "words"
))
