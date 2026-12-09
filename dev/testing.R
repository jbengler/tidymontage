
library(dplyr)
library(tidyr)

targets <- tribble(
  ~channel,          ~target,
  "Cy3",             "HA-BCL-xL",
  "Alexa Fluor 488", "eGFP-L6",
  "DAPI",            "nuclei"
)

images <- read_images(list.files("demo_images", "\\.ome\\.tif$", full.names = TRUE)) |>
  mutate(mutant = if_else(grepl("I56A", filepath), "I56A", "L59A")) |>
  left_join(targets, by = "channel")

fig <- montage_data(images)

# Data from montage_gadget(fig)
fig <-
  montage_data(images) |>
  mark_crop("crop", width = 24.8, height = 39.6, at = tibble::tribble(
    ~file,                                                             ~x,   ~y, ~angle,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 802,  773,   -9.4,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 709, 1044,      0
  )) |>
  mark_zoom("zoom", width = 10.3, at = tibble::tribble(
    ~file,                                                             ~x,  ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 858, 643,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 762, 872
  ))

montage_gadget(fig)


fig |>
  tidymontage(x = mutant) |>
  add_crop() |>
  add_zoom() |>
  add_merge(Cy3, "Alexa Fluor 488") |>
  add_scale_bar()

fig |>
  tidymontage(x = mutant, layout = layout_hero(stack = FALSE)) |>
  add_crop() |>
  add_zoom() |>
  add_merge(Cy3, "Alexa Fluor 488") |>
  adjust_size(150) |>
  add_scale_bar()

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom")) |>
  add_crop() |>
  add_zoom() |>
  add_merge(Cy3, "Alexa Fluor 488") |>
  adjust_size(150) |>
  add_scale_bar()

