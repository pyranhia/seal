# =============================================================================
# build_clusters(): group the tracks that share at least one frame
# =============================================================================
# A track is (video, track_id): the same track_id in two videos is two
# different tracks. Two tracks of the same video seen on the same frame (same
# image) are linked, and the link spreads: A linked to B, B linked to C gives
# one cluster {A, B, C}, even if A and C share no frame.
# Why: if linked tracks ended up in train and test, the same image would be on
# both sides. The split draws clusters, not tracks.
#
# Method: a graph. Tracks and images are the vertices, an edge says "this track
# is on this image". The groups of vertices linked directly or step by step are
# the "connected components" of the graph: igraph::components() finds them.

#' Group tracks that share a frame into clusters
#'
#' Two tracks of the same video seen on the same frame are linked, and the
#' link spreads from track to track. Linked tracks form a cluster.
#'
#' @param det The detections, `x$detections` from [read_viame_csv()]. Columns
#'   used: `video`, `track_id`, `frame_id`.
#'
#' @return A tibble with one row per track, sorted by `video` and `track_id`,
#'   and the columns `video`, `track_id` and `cluster_id` (for example
#'   `"V1_C02"`: clusters are numbered within each video, in the order of
#'   `track_id`).
#' @export
build_clusters <- function(det) {
  # 1. Edges: a track is linked to each image it appears on. distinct(): two
  #    rows of a track on the same frame make one edge. Names start with
  #    "track" or "image": without it, track 0 and frame 0 of V1 would both be
  #    "V1 0", one single vertex, and would create false links.
  edges <- det |>
    dplyr::distinct(video, track_id, frame_id) |>
    dplyr::transmute(
      track = stringr::str_c("track ", video, " ", track_id),
      image = stringr::str_c("image ", video, " ", frame_id)
    )

  # 2. The graph, then its connected components. groups is a vector of group
  #    numbers, named by vertex (tracks AND images).
  graph <- igraph::graph_from_data_frame(edges, directed = FALSE)
  groups <- igraph::components(graph)$membership

  # 3. One row per track, with its group: groups is read with the name of each
  #    track. unname() keeps the numbers only.
  tracks <- det |>
    dplyr::distinct(video, track_id) |>
    dplyr::arrange(video, track_id) |>
    dplyr::mutate(
      group = unname(groups[stringr::str_c("track ", video, " ", track_id)])
    )

  # 4. Readable name. Group numbers run over the whole export (V2 can start at
  #    group 2): we renumber within each video. unique(group) lists the groups
  #    in order of first appearance (tracks sorted by track_id), match() gives
  #    the position of each group in that list: 1, 2, 3...
  #    sprintf(): video, "_C", then the number on two digits (1 gives "01").
  tracks |>
    dplyr::group_by(video) |>
    dplyr::mutate(cluster_rank = match(group, unique(group))) |>
    dplyr::ungroup() |>
    dplyr::transmute(
      video,
      track_id,
      cluster_id = sprintf("%s_C%02d", video, cluster_rank)
    )
}
