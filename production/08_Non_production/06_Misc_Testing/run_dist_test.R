source("production/08_Non_production/06_Misc_Testing/diagnose_disturbance_parity.R")

diagnose_disturbance_parity(
  baseline_dir = "//afssxgtacnas104/TreeMap/03_Outputs/05_Target_Rasters/v2023/masked/z01",
  candidate_dir = "//afssxgtacnas104/TreeMap/03_Outputs/05_Target_Rasters/2023_refactor_test_v2/masked/z01",
  output_dir = "//afssxgtacnas104/TreeMap/03_Outputs/05_Target_Rasters/2023_refactor_test_v2/eval",
  zone_label = "z01"
)