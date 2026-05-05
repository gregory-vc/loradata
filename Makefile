.PHONY: all renv snapshot chapter4-data chapter3-analysis chapter4-figures chapter4-tables chapter4-copy-figures superset-check shiny-check check doc rmd clean

renv:
	Rscript -e 'renv::install(c("here", "tidyverse", "readr", "xts", "lmtest", "forecast", "psych", "abind", "neuralnet", "randomForest", "e1071", "TSLSTM", "reticulate", "tensorflow", "keras", "xtable"))'
	Rscript -e 'renv::snapshot()'

snapshot:
	Rscript -e 'renv::snapshot()'

PANDOC_OPTS = --from=markdown+emoji+raw_tex \
	--pdf-engine=/Library/TeX/texbin/xelatex \
	--syntax-highlighting=tango \
	-V colorlinks=true \
	-V mainfont="Times New Roman" -V monofont="Menlo" \
	--resource-path=".:figures:assets"

RSCRIPT = Rscript --vanilla
R_LIB = $(CURDIR)/.r-lib
export R_LIBS_USER := $(R_LIB)
export LORAWAN_R_LIB := $(R_LIB)

all: check doc rmd

chapter4-data:
	mkdir -p $(R_LIB)
	mkdir -p chapter4/ggplot2/data chapter4/shiny/data chapter4/superset/data
	cd chapter4/ggplot2 && $(RSCRIPT) scripts/00_prepare_data.R
	cp chapter4/ggplot2/output/lorawan_hourly_wide.csv chapter4/ggplot2/data/lorawan_hourly_wide.csv
	cp chapter4/ggplot2/output/lorawan_hourly_long.csv chapter4/ggplot2/data/lorawan_hourly_long.csv
	cp chapter4/ggplot2/output/node_coordinates.csv chapter4/ggplot2/data/node_coordinates.csv
	cp chapter4/ggplot2/output/node_summary.csv chapter4/ggplot2/data/node_summary.csv
	cp chapter4/ggplot2/output/lorawan_hourly_wide.csv chapter4/shiny/data/lorawan_hourly_wide.csv
	cp chapter4/ggplot2/output/lorawan_hourly_long.csv chapter4/shiny/data/lorawan_hourly_long.csv
	cp chapter4/ggplot2/output/node_summary.csv chapter4/shiny/data/node_summary.csv
	cp chapter4/ggplot2/output/lorawan_hourly_long.csv chapter4/superset/data/lorawan_superset_dataset.csv
	cp chapter4/ggplot2/output/node_coordinates.csv chapter4/superset/data/node_coordinates.csv
	cp chapter4/ggplot2/output/node_summary.csv chapter4/superset/data/node_summary.csv
	python3 chapter4/superset/scripts/00_make_superset_db.py

chapter3-analysis: chapter4-data
	cd chapter3 && $(RSCRIPT) scripts/01_statistical_analysis.R

chapter4-figures: chapter4-data
	cd chapter4/ggplot2 && $(RSCRIPT) scripts/01_ggplot_visuals.R

chapter4-tables:
	cd chapter4/ggplot2 && $(RSCRIPT) scripts/02_table_screenshots.R

chapter4-copy-figures: chapter4-figures chapter4-tables
	mkdir -p figures figures/tables
	cp chapter4/ggplot2/output/fig4_1_timeseries.png figures/fig4_1_timeseries.png
	cp chapter4/ggplot2/output/fig2_4_rssi_distribution.png figures/fig2_4_rssi_distribution.png
	cp chapter4/ggplot2/output/fig2_5_temp_group_boxplot.png figures/fig2_5_temp_group_boxplot.png
	cp chapter4/ggplot2/output/fig4_2_temp_scatter.png figures/fig4_2_temp_scatter.png
	cp chapter4/ggplot2/output/fig4_3_correlation_heatmap.png figures/fig4_3_correlation_heatmap.png
	cp chapter4/ggplot2/output/fig4_1_r_visuals_composite.png figures/fig4_1_r_visuals_composite.png
	cp chapter4/ggplot2/output/tables/*.png figures/tables/
	cp chapter4/superset/screenshots/dashboard_superset.png figures/dashboard_superset.png
	cp chapter4/shiny/www/shiny_app.png figures/shiny_app.png

superset-check: chapter4-data
	test -s chapter4/superset/data/lorawan_superset.db
	test -s chapter4/superset/docker-compose.yml
	test -s chapter4/superset/superset_config.py
	test -s chapter4/superset/scripts/01_configure_superset.py
	python3 -c 'import sqlite3; con = sqlite3.connect("chapter4/superset/data/lorawan_superset.db"); tables = {r[0] for r in con.execute("select name from sqlite_master where type in (\"table\", \"view\")")}; assert {"lorawan_long", "node_coordinates", "node_summary", "daily_network"} <= tables'

shiny-check:
	mkdir -p $(R_LIB)
	cd chapter4/shiny && $(RSCRIPT) -e '.libPaths(c(Sys.getenv("LORAWAN_R_LIB"), .libPaths())); app <- source("app.R", local = TRUE)$$value; stopifnot(inherits(app, "shiny.appobj")); message("Shiny app OK")'

check: chapter3-analysis chapter4-figures superset-check shiny-check

doc: report.pdf

report.pdf: report.md chapter4-copy-figures
	pandoc report.md -o report.pdf $(PANDOC_OPTS)

rmd: report.Rmd

report.Rmd: report.md
	cp report.md report.Rmd

clean:
	rm -f report.pdf report.Rmd
