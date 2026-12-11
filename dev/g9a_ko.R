library(dplyr)
library(tidyr)

targets <- tribble(
  ~channel,          ~target,
  "C1",             "H3K9me2",
  "C2", "NLS-RFP",
  "C3",            "G9a",
  "C4",            "nuclei"
)

images <- read_images(list.files("demo_images/g9a_ko/", "\\.ome\\.tif$", full.names = TRUE)) |>
  mutate(virus = stringr::str_extract(filepath, "guide 3|guide 6|NTC")) |>
  left_join(targets, by = "channel")

fig <- montage_data(images)

# Data from montage_gadget(fig)
fig <-
  montage_data(images) |>
  mark_crop("crop", width = 132.3, height = 133, at = tibble::tribble(
    ~file,                                                                                ~x,   ~y,
    "20261127_NGN2-14_guide 3_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1243,  564,
    "20261127_NGN2-14_guide 6_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1463,  575,
    "20261127_NGN2-14_NTC_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif",     1597, 1033
  )) |>
  mark_zoom("zoom", width = 42, height = 32.9, at = tibble::tribble(
    ~file,                                                                                ~x,   ~y,
    "20261127_NGN2-14_guide 3_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1083,  544,
    "20261127_NGN2-14_guide 6_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1478,  767,
    "20261127_NGN2-14_NTC_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif",     1728, 1270
  )) |>
  mark_arrows("arrows", at = tibble::tribble(
    ~file,                                                                                ~x,   ~y,
    "20261127_NGN2-14_guide 3_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1051,  545,
    "20261127_NGN2-14_guide 3_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1114,  512,
    "20261127_NGN2-14_guide 6_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1412,  802,
    "20261127_NGN2-14_guide 6_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif", 1479,  765,
    "20261127_NGN2-14_NTC_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif",     1703, 1316,
    "20261127_NGN2-14_NTC_H3K9me2-647_G9aKO-555_G9a-488_Hoechst_processed.ome.tif",     1755, 1246
  ))

montage_gadget(fig)


fig |>
  tidymontage(x = target, y = virus, target = c("nuclei", "NLS-RFP", "G9a", "H3K9me2")) |>
  add_crop() |>
  add_zoom() |>
  add_scale_bar() |>
  add_arrows() |>
  adjust_size(width = 100) |>
  save_montage("g9a_ko_big.png")

