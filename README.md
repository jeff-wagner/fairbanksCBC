The <i>Fairbanks CBC Data Portal</i> presents results from the Arctic Audubon Society's annual <a href="https://www.arcticaudubon.org/christmas-bird-count-1" target="_blank">Fairbanks Christmas Bird Count</a> since 1964. The count is part of the National Audubon Society's <a href="https://www.audubon.org/community-science/christmas-bird-count" target="_blank">Christmas Bird Count</a>, a nationwide winter tradition that now extends across the Americas.

**Links**

* **App:** [https://jeff-wagner-arcticauduboncbc.share.connect.posit.cloud/](https://jeff-wagner-arcticauduboncbc.share.connect.posit.cloud/)
* **Github:** [https://github.com/jeff-wagner/fairbanksCBC/ ](https://github.com/jeff-wagner/fairbanksCBC/)

![Screenshot of CBC data portal](fairbanksCBC_screenshot.png) 


**Features**

* Users can explore species observations and search effort measures by year from 1964-present
* Year in Review: highlights, new highs and notable misses for any count
* What to Look For: a printable checklist for the next count
* Species Observations: graph one species, compare up to four, or see which have changed the most
* Trends with 95% credible intervals for birds per field hour, from a Bayesian model fitted with [**NIMBLE**](https://r-nimble.org/). The app reads saved results and does not need NIMBLE. The methods are described in the app (`www/methods.Rmd`); update them there if a model changes
* Count Areas: a map of where each species is found, and how trends differ among the nine areas
* All-time Species Records: a sortable table of highs, firsts and rarities
* Data and graph downloads, and shareable links
* Google Analytics (`www/google-analytics.html`) measures how users interact with the app
* All figures share one style, set in `R/charts.R`
* The application layout is made with [**shinydashboard**](https://rstudio.github.io/shinydashboard/)

**Planned Updates**

* Count-day weather
* Count history, and information on taking part

**Yearly Update**

1. Add the new year's column to `data/cbc_data_counts.csv` and `data/cbc_data_effort.csv`. All tabs pick up the new year from there.
   * Counts: use -1 for birds seen in count week only, and 0 for birds not seen.
   * Effort: leave a cell blank if it was not recorded. A 0 means it really was zero.
   * `parties` and `participants` include feeder watchers, and `total_hours` includes feeder hours.
   * Per-hour figures use the hours by car, foot, ski/snowshoe and other means, not feeder hours, so check those first.
   * Add rows for the year to `data/cbc_area_counts.csv` (field and feeder birds in each count area; leave out zeros) and `data/cbc_area_effort.csv` (hours in each area). The field-only figures and the Count Areas map come from these.
   * If a sheet's total for a species does not match its count areas, use the sum of the areas.
2. If a new species was added, run `Rscript data-raw/fetch_species_photos.R` and check the new photo, credit and link.
3. Refit the species trends with `Rscript data-raw/fit_trends.R` and commit the two files it saves in `data/`. It takes about five minutes and needs the `nimble` and `coda` packages and a C++ compiler ([Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows). Refit after any change to counts or field hours since 2003; a test fails until you do.
4. Run the tests with `Rscript -e 'testthat::test_dir("tests/testthat")'`. They check that the new year's totals add up, among other things. If the published sheet itself is inconsistent, note it in `tests/testthat/known-data-issues.csv`. Remove a note once its data is fixed.
5. Start the app with `Rscript -e 'shiny::runApp()'` and look at Year in Review for the new year.
6. Release a new minor version (see below), then deploy.

**Deploying**

Merging to GitHub does not update the live app. After a release, from an up-to-date `main` in the local app folder:

```
Rscript -e "rsconnect::deployApp(appId = '01a20f7d-9929-5f9b-907a-3cc69dce67ec', account = 'jeff-wagner', server = 'connect.posit.cloud', appFiles = system('git ls-files', intern = TRUE))"
```

The `appId` makes this update the existing app rather than create another. Then open the app and check the version number in the sidebar.

**Versions**

Releases follow [Semantic Versioning](https://semver.org/), and each one has a matching Git tag such as `v1.2.0`. For this app:

* **Major** (2.0.0): breaks something people rely on, such as old shared links or the columns in the CSV downloads
* **Minor** (1.3.0): adds a feature, a tab or a new count year
* **Patch** (1.2.1): fixes a bug, a typo or existing data

To release, update `VERSION` and add an entry at the top of `www/releases.Rmd`, then tag the merged commit.

**Acknowledgements**

* Species photos are from Wikimedia Commons under their own licenses. Credits are shown in the app and listed in `data/species_info.csv`.

* Special thanks to Alessio Benedetti and her [*Biodiversity in National Parks*](https://github.com/abenedetti/bioNPS/) app, from which I drew much inspiration. 

<a rel="license" href="http://creativecommons.org/licenses/by-nc-sa/4.0/"><img alt="Creative Commons License" style="border-width:0" src="https://i.creativecommons.org/l/by-nc-sa/4.0/80x15.png" /></a> This work is licensed under a <a rel="license" href="http://creativecommons.org/licenses/by-nc-sa/4.0/">Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International License.</a>
