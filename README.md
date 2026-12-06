# TAFS — Project 3 (R Shiny)

## Run locally
Open RStudio, set the working directory to this folder (the one with app.R), then run:

```r
install.packages(c("shiny", "bslib", "dplyr", "ggplot2", "tidyr", "Matrix", "png", "jpeg", "DT", "scales", "htmltools"))
shiny::runApp(".")
```

The installation command is only needed for missing packages. Do not place install.packages() inside app.R.

## Structure
- PCA/: original PCA UI/server and saved model/image data
- Data1/: supplied Data1_p3.zip analysis and CSV files
- Data2/: original Data2 modules, matrix/metadata data and image resources; standalone entry point converted into UI/server functions
- AI/: ethics statement and unfinished disclosure/reflection/contribution template
- app.R: single root entry point

## Before submitting or deploying
- The supplied Data1_p3.zip is the earlier version, not Data1_p3(피드백반영_1).zip. Replace it only if your team confirms the revised version should be used.
- Verify every tab and interaction locally; this package was statically integrated, not executed in R.
- Verify Data2's hypothesis labels and selected industries against the final Data1 results. The original Data2 analysis is preserved.
- Complete the AI tab with each member's actual work, reflection and personal signature. Disclose this integration assistance. Do not claim signatures on behalf of members.
- The assignment requires a separate Python Streamlit app too. This archive supplies Shiny only; no Streamlit sources were provided.
- PCA shoe data are for this course only. Verify the data license/privacy rules and instructor's permitted deployment/sharing settings before uploading. Use a private repository and restricted access if permitted; do not make course-only data publicly accessible. Verify licensing/privacy of accident-report data too.
- Upload the contents of this folder with the root app.R, preserving subfolders, then select app.R as the entry point in your deployment platform.
- The raw XLSX was omitted because the existing app does not read it at runtime. Keep it in your original local archive.
- Linux deployment may require a Korean font (Noto Sans CJK KR) for plots that use Korean labels.
