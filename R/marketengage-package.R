#' marketengage: modular marketing exposure analysis
#'
#' `marketengage` relates marketing exposure to product-matched activity in other
#' channels using paired windows before and after each exposure. Its functions
#' can be composed individually or run together with [run_marketing_analysis()].
#'
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  ".data", "activity", "activity_count", "after", "analysis_id",
  "anchor_date", "any_after", "any_before", "before", "interaction_id",
  "change", "content_pack_name", "sequence", "segment", "end_date",
  "entity_id", "tier", "message_duration", "message_name", "period",
  "n_interactions", "n_events", "n_content_items", "product", "start_date", "touches",
  "window_days", "window_label", "event_date"
))
