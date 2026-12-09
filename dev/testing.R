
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

# Data from montage_gadget(my_montage)
my_montage <-
  montage_data(images) |>
  mark_crop("crop", width = 68.5, at = tibble::tribble(
    ~file,                                                             ~x,  ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 805, 766,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 574, 948
  )) |>
  mark_zoom("zoom", width = 10.9, height = 38.5, follow_crop = FALSE, at = tibble::tribble(
    ~file,                                                             ~x,  ~y, ~angle,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 752, 674,  -47.9,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 574, 783,   62.5
  )) |>
  mark_arrows("set", at = tibble::tribble(
    ~file,                                                              ~x,   ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 1091,  814,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif",  976,  930,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif",  817,  910,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif",  487,  920,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif",  784, 1138,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif",  870, 1046
  ))

montage_gadget(my_montage)

my_montage |>
  tidymontage(x = mutant) |>
  add_crop() |>
  add_zoom() |>
  add_merge(Cy3, "Alexa Fluor 488") |>
  add_arrows()

my_montage |>
  tidymontage(x = mutant, layout = layout_hero(stack = TRUE)) |>
  add_crop() |>
  add_zoom() |>
  add_merge(Cy3, "Alexa Fluor 488") |>
  add_arrows() |>
  adjust_size(150)

