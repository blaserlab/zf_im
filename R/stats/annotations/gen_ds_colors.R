library(RColorBrewer)
library(colorspace)

data("embed_raw", package = "zfcht.cellcounter.datapkg")

pick_farthest <- function(candidates, anchors, k = 5) {
  cand_lab <- as(hex2RGB(candidates), "LAB")@coords
  anc_lab  <- as(hex2RGB(anchors), "LAB")@coords

  d_to_anchor <- apply(cand_lab, 1, function(v) {
    min(sqrt(rowSums((anc_lab - matrix(v, nrow(anc_lab), 3, byrow = TRUE))^2)))
  })

  picked <- character(0)

  for (i in seq_len(k)) {
    if (length(picked) == 0) {
      idx <- which.max(d_to_anchor)
    } else {
      picked_lab <- as(hex2RGB(picked), "LAB")@coords
      d_to_picked <- apply(cand_lab, 1, function(v) {
        min(sqrt(rowSums((picked_lab - matrix(v, nrow(picked_lab), 3, byrow = TRUE))^2)))
      })
      idx <- which.max(pmin(d_to_anchor, d_to_picked))
    }

    picked <- c(picked, candidates[idx])
    candidates <- candidates[-idx]
    cand_lab <- cand_lab[-idx, , drop = FALSE]
    d_to_anchor <- d_to_anchor[-idx]
  }

  picked
}

## all the colors from main methods
anchors <- c("#E41A1C", "#B8860B", "#D55E00")

cands <- unique(unlist(lapply(
  rownames(brewer.pal.info),
  \(p) brewer.pal(brewer.pal.info[p, "maxcolors"], p)
)))

# remove very dark + very light
rgb_mat <- t(col2rgb(cands)) / 255

brightness <- rowMeans(rgb_mat)
chroma <- apply(rgb_mat, 1, max) - apply(rgb_mat, 1, min)

hex_ok <- cands[
  !(toupper(cands) %in% toupper(anchors)) &
    rowMeans(rgb_mat) > 0.25 &
    rowMeans(rgb_mat) < 0.75 &
    apply(rgb_mat, 1, max) < 0.92
]

## all the datasets
all_ds <- sort(unique(unlist(gen_model_train_set)))

gen_ds_membership <- tibble(dataset = all_ds) |>
  mutate(
    micro_sam    = dataset %in% gen_model_train_set$micro_sam,
    cellpose_sam = dataset %in% gen_model_train_set$cellpose_sam,
    stardist     = dataset %in% gen_model_train_set$stardist,
  ) |>
  mutate(
    membership_code = case_when(
      dataset %in% gen_model_train_set$keyence ~ "keyence",
      dataset %in% gen_model_train_set$chem_screen ~ "chem_screen",
      micro_sam & cellpose_sam & stardist ~ "micro+cellpose+stardist",
      micro_sam & cellpose_sam ~ "micro+cellpose",
      micro_sam & stardist ~ "micro+stardist",
      cellpose_sam & stardist ~ "cellpose+stardist",
      micro_sam ~ "micro_sam",
      cellpose_sam ~ "cellpose_sam",
      stardist ~ "stardist",
      TRUE ~ "none"
    )
  )

embed_labelled <- embed_raw %>%
  separate(
    key,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) %>%
  mutate(across(c(dataset, subdataset), ~na_if(.x, ""))) |>
  left_join(gen_ds_membership |> select(dataset, membership_code), by = "dataset")

## getting all unique memberships
membership_levels <- sort(unique(embed_labelled$membership_code))
membership_levels

fixed_cols <- method_color_map[
  intersect(names(method_color_map), membership_levels)
]

n_needed_colors <- length(setdiff(membership_levels, names(fixed_cols)))

chosen <- pick_farthest(cands, anchors, k = n_needed_colors)

gen_ds_pal <- c(
  fixed_cols,
  setNames(chosen, setdiff(membership_levels, names(fixed_cols)))
)

## saving as Rda so can put in .configs
save(gen_ds_pal, file = "~/xavier_workspace/zf_im/R/stats/intermed_files/gen_ds_pal.Rda")
save(gen_ds_membership, file = "~/xavier_workspace/zf_im/R/stats/intermed_files/gen_ds_membership.Rda")
