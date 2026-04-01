## works.
## I like this figure.  Should work it in
## should precalculate pcas and save in data pkg
## avoid using X as a global variable name.  Wrap it in a function if you need to use X.

library(Rtsne)

embed_labelled <- embed_raw |>
  separate(
    key,
    into  = c("dataset", "subdataset"),
    sep   = ":",
    fill  = "right",
    extra = "merge"
  ) %>%
  mutate(across(c(dataset, subdataset), ~na_if(.x, ""))) |>
  left_join(gen_ds_membership |> select(dataset, membership_code), by = "dataset") |>
  filter(!is.na(dataset)) |>
  group_by(dataset) |>
  slice_sample(n = 200) |>
  ungroup()


X <- embed_labelled %>%
  column_to_rownames(var = "path") |>
  select(where(is.numeric) & starts_with("e")) |>
  as.matrix()

set.seed(42)
perp <- max(5, min(30, floor((nrow(X) - 1) / 3)))

tsne_res <- Rtsne(
  X,
  perplexity = perp,
  pca = TRUE,
  check_duplicates = FALSE,
  verbose = TRUE
)

tsne_points <- tibble(
  path   = rownames(X),
  tsne_1 = tsne_res$Y[, 1],
  tsne_2 = tsne_res$Y[, 2]
) %>%
  left_join(embed_labelled |> select(path, dataset, subdataset, membership_code), by = "path")

gen_ds_tsne <- ggplot(tsne_points, aes(tsne_1, tsne_2, color = membership_code)) +
  geom_point(alpha = 0.7, size = 1.2) +
  labs(
    x = NULL, y = NULL
  ) +
  scale_color_manual(values = gen_ds_pal, drop = FALSE) +
  theme(legend.position = "none")

