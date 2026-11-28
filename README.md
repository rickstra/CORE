# CORE 
## The Cirrhosis Outcome Risk Estimator

- **calculator:** Source code for the web calculator available at CORE-model.com
- **docs:** Static web calculator (HTML/JS), served by GitHub Pages at CORE-model.com
- **tools:** Scripts that export reference values from `calculator/CORE_all.R` and check the web version against them (`Rscript tools/export_for_web.R`, then `node tools/check_web_model.mjs`), and that build and validate the downloadable R, Stata and Python code (`python3 tools/build_downloads.py`, then `python3 tools/check_downloads.py`)
- **validation:** Code and instructions for validating the CORE model on a new dataset.

The web calculator is available at www.CORE-model.com

Alternatively, it is available at [rickstra.shinyapps.io/CORE][shinyapps_link]

[shinyapps_link]: https://rickstra.shinyapps.io/CORE
