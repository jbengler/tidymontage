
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
  mark_crop("crop", width = 48.4, at = tibble::tribble(
    ~file,                                                             ~x,   ~y, ~angle,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 931,  767,  -15.9,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 657, 1031,      0
  )) |>
  mark_zoom("zoom", width = 11.4, height = 15.2, at = tibble::tribble(
    ~file,                                                             ~x,  ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 835, 626,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 490, 892
  )) |>
  mark_zoom("zoom 2", width = 12.8, height = 16.8, at = tibble::tribble(
    ~file,                                                              ~x,   ~y, ~angle,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 1067,  917,    4.5,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif",  828, 1088,     NA
  )) |>
  mark_arrows("arrows", at = tibble::tribble(
    ~file,                                                             ~x,   ~y,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 490,  851,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 470, 1195,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 860, 1158,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 754,  818,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 715, 1076
  ))

montage_gadget(fig)


fig |>
  tidymontage(x = mutant) |>
  add_crop() |>
  add_zoom("zoom") |>
  add_zoom("zoom 2") |>
  add_merge(Cy3, "Alexa Fluor 488") |>
  add_arrows() |>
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

