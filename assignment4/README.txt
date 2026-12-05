Homework 4 — The Spatial Distribution of Farmers Markets in Philadelphia
Point pattern analysis of 62 farmers market records, Philadelphia, 2013

Authors: Qiwen Bian, Manching Ho, and Fujia Zheng.

Reading the results
-------------------
HW4_report.pdf is the final report. HW4_LaTeX.zip contains its LaTeX
source and all figures. The output/ folder contains the R tables and
figures, the ArcGIS Pro tool output, and the session logs for each R
stage.

Nearest neighbor analysis and the K-function were run in ArcGIS Pro with
the settings specified by the assignment, and repeated in R:

  Average Nearest Neighbor
    Input feature class:  Philadelphia_Farmers_Markets201302
    Distance method:      Euclidean
    Area:                 3970679605 sq ft (Philadelphia boundary,
                          142.4 sq mi)

  Multi-Distance Spatial Cluster Analysis (Ripley's K Function)
    Number of distance bands:      10
    Compute confidence envelope:  99 permutations
    Beginning distance:            0
    Distance increment:            2500 ft
    Weight field:                  (blank)
    Boundary correction:           Simulate outer boundary values
    Study area method:             User provided study area feature class
    Study area feature class:      Philadelphia

ArcGIS Pro output is saved as screenshots:
  fig_03b_arcgis_nna_screenshot.png        (nearest neighbor summary)
  fig_06_arcgis_k_function_chart.png       (K-function chart)
  fig_06b_arcgis_k_summary_screenshot.png  (K-function summary table)
The values were transcribed into table_01b_arcgis_nna_summary.csv and
table_03_arcgis_kfunction_values.csv. K values in the latter are derived
from the reported L(d) as K = pi * L(d)^2.

The R analysis uses Ripley's isotropic edge correction (spatstat), so it
is a comparison with the ArcGIS Pro results rather than a replication.

Main results
------------
Nearest neighbor analysis: the mean nearest neighbor distance is 3,112.9
ft against 4,001.4 ft expected under complete spatial randomness
(R = 0.778, z = -3.34, p = 0.0008). ArcGIS Pro and R agree. Markets are
clustered.

K-function, ArcGIS Pro: observed K is above the upper envelope at 9 of
the 10 distances (5,000-25,000 ft). At 2,500 ft it is inside the
envelope.

K-function, R: observed K is above the envelope at all 10 distances.

Population-adjusted K-function (R, Kinhom, 2000 ZIP population): the
observed curve is inside the envelope at all 10 distances.

Income: the map shows no simple relationship between ZIP median
household income (2000) and the presence of markets.

Reproduce
---------
The R scripts are in code/ and run through render_report.R:

  cd assignment4
  Rscript code/render_report.R --all

Note: render_report.R also renders the earlier R Markdown draft of the
report (code/HW4_analysis.Rmd) into output/. That draft is superseded by
HW4_report.pdf, which is built from the LaTeX source in HW4_LaTeX.zip.

Compile the final report: unzip HW4_LaTeX.zip, then run
  tectonic HW4_report.tex

Data
----
Course-supplied shapefiles: Philadelphia_Farmers_Markets201302 (markets,
2013, PASDA), Philadelphia (city boundary), Philadelphia_ZipCodes
(Pop2000 and MedIncome from Census 2000). All layers use EPSG:2272
(US survey feet).
