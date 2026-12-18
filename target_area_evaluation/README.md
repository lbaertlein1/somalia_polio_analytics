# Target area evaluation, Banadir

Code for the draft analysis of where vaccination teams missed buildings during the November 2026 SNID, and of which target area grid to use in the next campaign.

Run the scripts from this folder, for example `Rscript scripts/ta_eval_stage3d_grade.R`. The input data are not in the repository. The scripts read them from `../vaccine_buddy/data/gts_data/` and from two other project folders, `health_area_adjuster` and `snid_nov2026_monitoring_app`.

## Scripts, in order

| Step | Scripts |
|---|---|
| Shared inputs and settings | `ta_eval_helpers.R` |
| Classify buildings as visited or missed | `label_buildings_vb_nov2026.R`, `stage1_building_labels_review.R` |
| Compare with LQAS surveyed households | `ta_eval_stage3j_survey_check.R` |
| Describe where buildings were missed | `ta_eval_stage2_descriptives.R`, `ta_eval_report_v4_where.R`, `ta_eval_report_v4_sites_borders.R`, `ta_eval_report_v4_border_check.R` |
| Review the coordination site locations | `coord_site_check_prep.R`, `coord_site_check.R`, `coord_site_check_classify.R`, `coord_site_check_effect.R` |
| Check gaps in the street map | `ms_roads_check.R`, `osm_ms_overlap.R` |
| Build the target area designs | `ta_eval_schemes.R`, `ta_eval_stage3c_build_all.R` |
| Compare the designs | `ta_eval_stage3a_nov_tas.R`, `ta_eval_stage3d_grade.R`, `ta_eval_stage3e_paired_street_vs_grid.R`, `ta_eval_stage3f_interval_accuracy.R`, `ta_eval_stage3g_buildings_near_points.R`, `ta_eval_stage3h_blocks.R`, `ta_eval_stage3i_coverage.R` |
| Export the 40 meter target areas | `ta_eval_stage4_export_40m.R` |
| Report | `ta_eval_report_v2_maps.R`, `ta_eval_report_v2_charts.R`, `ta_eval_report_final.R` |
| Slide deck | `ta_eval_deck_maps.R`, `ta_eval_deck_maps2.R`, `ta_eval_deck.py` |
