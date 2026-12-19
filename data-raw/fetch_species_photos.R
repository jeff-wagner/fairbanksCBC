# ---------------------------------------------------------------------------
# Build data/species_info.csv and www/species/ photos
#
# Run by hand from the app folder when a new species is added to the counts:
#   Rscript data-raw/fetch_species_photos.R
# The app itself never runs this. Photos are the lead images of each species'
# English Wikipedia article, and only freely licensed ones are kept. Species
# that already have a row in the CSV are skipped, so hand edits survive and an
# interrupted run can simply be started again. Check new photos and credits by
# eye: an article title can match something that is not a bird.
#
# All About Birds blocks scripts, so its links are built from the site's
# address pattern and are NOT checked here. Click new ones once by hand.
# ---------------------------------------------------------------------------

library(curl)
library(jsonlite)

info_file <- "data/species_info.csv"
photo_dir <- "www/species"
agent <- "fairbanks-cbc-photo-script/1.0 (R)"
dir.create(photo_dir, showWarnings = FALSE)

# Names that differ between the count data and the reference sites
wiki_names <- c(
  "Merlin" = "Merlin (bird)",
  "Northern Goshawk" = "American goshawk",
  "Ring-necked Pheasant" = "Common pheasant",
  "Rock Pigeon" = "Rock dove"
)
guide_names <- c(
  "Great Grey Owl" = "Great Gray Owl",
  "Northern Goshawk" = "American Goshawk"
)
# Eurasian species without an All About Birds page
not_in_guide <- c("Gray-headed Chickadee", "Rustic Bunting")

# Fetch a URL, waiting as long as the server asks when it says to slow down
polite_get <- function(url, tries = 5) {
  for (i in seq_len(tries)) {
    res <- curl_fetch_memory(url, new_handle(useragent = agent, timeout = 30))
    if (res$status_code == 200) return(res$content)
    if (res$status_code != 429) break
    wait <- suppressWarnings(as.numeric(
      parse_headers_list(res$headers)[["retry-after"]]
    ))
    Sys.sleep(if (length(wait) && !is.na(wait)) wait + 1 else 10)
  }
  stop("HTTP ", res$status_code, " for ", url)
}

api <- function(host, titles, ...) {
  q <- list(
    format = "json", formatversion = "2", action = "query", redirects = "1",
    titles = paste(titles, collapse = "|"), ...
  )
  url <- paste0(
    "https://", host, "/w/api.php?",
    paste(names(q), vapply(q, curl_escape, ""), sep = "=", collapse = "&")
  )
  fromJSON(rawToChar(polite_get(url)), simplifyVector = FALSE)$query
}
batches <- function(x, n = 40) split(x, ceiling(seq_along(x) / n))

plain <- function(x) {
  x <- gsub("<[^>]+>", "", if (is.null(x)) "" else x)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  trimws(gsub("[[:space:]]+", " ", x))
}

# Follow the API's "from -> to" title changes
follow <- function(title, changes) {
  for (ch in changes) if (identical(ch$from, title)) return(ch$to)
  title
}

counts <- read.csv("data/cbc_data_counts.csv", check.names = FALSE)
species <- sub("^Common Redpoll.*", "Redpoll", counts$Species)
species <- setdiff(species[!grepl(" sp\\.$|^Total", species)], "Hoary Redpoll")
done <- if (file.exists(info_file)) read.csv(info_file) else NULL
todo <- setdiff(species, done$Species)

for (group in batches(todo)) {
  titles <- ifelse(group %in% names(wiki_names), wiki_names[group], group)
  wiki <- api("en.wikipedia.org", titles, prop = "pageimages",
              piprop = "name", pilimit = "50")
  page_title <- vapply(titles, function(t) {
    follow(follow(t, wiki$normalized), wiki$redirects)
  }, "")
  image <- vapply(page_title, function(t) {
    for (p in wiki$pages) {
      if (identical(p$title, t) && !is.null(p$pageimage)) return(p$pageimage)
    }
    ""
  }, "")

  commons <- api(
    "commons.wikimedia.org", paste0("File:", gsub("_", " ", image[image != ""])),
    prop = "imageinfo", iiprop = "url|extmetadata", iiurlwidth = "330",
    iiextmetadatafilter = "LicenseShortName|Artist"
  )
  files <- setNames(
    lapply(commons$pages, function(p) p$imageinfo[[1]]),
    vapply(commons$pages, function(p) p$title, "")
  )

  for (i in seq_along(group)) {
    s <- group[i]
    on_guide <- !s %in% not_in_guide
    name <- if (s %in% names(guide_names)) guide_names[[s]] else s
    row <- data.frame(
      Species = s,
      Guide = if (on_guide) "All About Birds" else "Wikipedia",
      GuideURL = if (on_guide) {
        paste0("https://www.allaboutbirds.org/guide/",
               gsub(" ", "_", gsub("'", "", name)), "/overview")
      } else {
        paste0("https://en.wikipedia.org/wiki/", gsub(" ", "_", page_title[i]))
      },
      Photo = "", Credit = "", License = "", SourceURL = ""
    )
    img <- files[[paste0("File:", gsub("_", " ", image[i]))]]
    license <- plain(img$extmetadata$LicenseShortName$value)
    if (!grepl("^(CC0|CC BY|Public domain)", license) || grepl("NC|ND", license)) {
      message(s, ": no photo, licence is '", license, "'")
    } else {
      file <- paste0(gsub("[^a-z]+", "-", tolower(s)), ".", tolower(tools::file_ext(img$descriptionurl)))
      writeBin(polite_get(img$thumburl), file.path(photo_dir, file))
      row$Photo <- file
      row$Credit <- plain(img$extmetadata$Artist$value)
      row$License <- license
      row$SourceURL <- img$descriptionurl
      Sys.sleep(0.5) # be gentle with the server
    }
    done <- rbind(done, row)
    write.csv(done[order(done$Species), ], info_file, row.names = FALSE)
  }
}
