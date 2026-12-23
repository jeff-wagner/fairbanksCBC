The <i>Fairbanks CBC Data Portal</i> presents results from the Arctic Audubon Society's annual <a href="https://www.arcticaudubon.org/christmas-bird-count-1" target="_blank">Fairbanks Christmas Bird Count</a> since 1964. The count is part of the National Audubon Society's <a href="https://www.audubon.org/community-science/christmas-bird-count" target="_blank">Christmas Bird Count</a>, a nationwide winter tradition that now extends across the Americas.

**Links**

* **App:** [https://connect.posit.cloud/jeff-wagner/content/01a20f7d-9929-5f9b-907a-3cc69dce67ec](https://connect.posit.cloud/jeff-wagner/content/01a20f7d-9929-5f9b-907a-3cc69dce67ec)
* **Github:** [https://github.com/jeff-wagner/fairbanksCBC/ ](https://github.com/jeff-wagner/fairbanksCBC/)

![Screenshot of CBC data portal](fairbanksCBC_screenshot.png) 


**Features**

* Users can explore species observations and search effort measures by year from 1964-present
* Year in Review: highlights, new highs and notable misses for any count
* What to Look For: a printable checklist for the next count
* Compare up to four species, and see which are increasing or decreasing
* Sortable table of records and rarities
* Data and graph downloads, and shareable links
* Google Analytics (`www/google-analytics.html`) measures how users interact with the app
* The application layout is made with [**shinydashboard**](https://rstudio.github.io/shinydashboard/)

**Planned Updates**

* Incorporation of spatial observation data (for available years) to display counts and trends by search area

* Count-day weather
* Count history, and information on taking part

**Yearly Update**

1. Add the new year's column to `data/cbc_data_counts.csv` (use -1 for count week only) and `data/cbc_data_effort.csv`. All tabs pick up the new year from there.
2. If a new species was added, run `Rscript data-raw/fetch_species_photos.R` and check the new photo, credit and link.
3. Run the tests with `testthat::test_dir("tests/testthat")`.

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
