# scripts/config.R: constants for the bioconductor-metadata pipeline.
VIEWS_URLS <- c(
  software   = "https://bioconductor.org/packages/release/bioc/VIEWS",
  annotation = "https://bioconductor.org/packages/release/data/annotation/VIEWS",
  experiment = "https://bioconductor.org/packages/release/data/experiment/VIEWS",
  workflows  = "https://bioconductor.org/packages/release/workflows/VIEWS")
CONFIG_YAML_URL <- "https://bioconductor.org/config.yaml"
# Repository path of each VIEWS category in bioconductor.org package URLs.
BIOC_REPO_PATHS <- c(
  software   = "bioc",
  annotation = "data/annotation",
  experiment = "data/experiment",
  workflows  = "workflows")

# Backoff between attempts at a bioconductor.org fetch, in seconds; one more
# attempt is made than there are waits. The previous 3 tries at 3s and 6s covered
# nine seconds, which a real outage walks straight through: bioconductor.org
# served 504 for at least eight minutes on 2026-07-26 and took the run with it.
# Holding the runner idle for a quarter hour is far cheaper than forfeiting the
# day's run. The first wait stays small because most failures are a one-off blip
# and DESCRIPTION fetches run once per package, so a costly first retry would
# multiply across the catalog.
RETRY_WAITS_S   <- c(5, 15, 30, 60, 120, 300, 600)

# Backoff for the fetches that run once per ITEM rather than once per run, in
# seconds. The budget above is worth waiting out for config.yaml and the four
# VIEWS files, where a failure kills the run and there is exactly one of each.
# It is the wrong trade for the per-item fetches, because it multiplies:
#
#   fetch_biocviews_dot  once per release branch; the oldest branches have no
#                        inst/dot/biocViewsVocab.dot at all (RELEASE_1_0 and
#                        RELEASE_1_5 return 404, RELEASE_1_8 onward do not), and
#                        the caller already treats failure as NULL
#   fetch_description    once per package across a ~2800 package catalog, inside
#                        a loop that logs a skip and moves on
#
# At the full budget, roughly 16 packages failing every attempt would consume
# the job's entire 300 minute timeout by themselves, so a partial upstream
# degradation would wedge the run instead of merely thinning that day's results.
# Giving up early on one item costs a day of that item's metadata, which is much
# the cheaper mistake.
ITEM_RETRY_WAITS_S <- c(5, 15, 30)
BIOC_ORG        <- "bioc"
BIOC_GIT_BASE   <- "https://github.com/bioc"          # git ls-remote <base>/<pkg>
BIOC_RAW_BASE   <- "https://raw.githubusercontent.com/bioc" # <base>/<pkg>/<branch>/DESCRIPTION
PUBLISH_REPO    <- "r-observatory/bioconductor-metadata"

# Tables holding state that cannot be rebuilt from upstream. A prior db must
# carry every one its manifest lists, with at least the rows listed there.
BIOC_STATE_TABLES <- c("bioc_build_reports", "bioc_build_status_history",
                       "bioc_views_history")

# Published schema version; a change forces the next run to publish.
# 2: bioc_vignettes, bioc_packages has_news and views_has_readme, bioc_authors ror_id and comment.
# 3: bioc_packages VIEWS fields, bioc_build_reports, bioc_build_status_history, bioc_views_history.
# 4: bioc_package_checksums.
BIOC_METADATA_SCHEMA <- 4L

# Floor for the names size gate: a live count below this is treated as a partial
# VIEWS fetch and the run reuses the prior bioc_names_all.
BIOC_LIVE_FLOOR <- 1500L

# Share of a category's current packages the VIEWS file of the release in
# development must list for in_devel to follow it. From release 3.6 on, the next
# release kept at least 90% of every category.
BIOC_DEVEL_FLOOR <- 0.8

# Published bioc_authors columns, in schema order.
BIOC_AUTHOR_COLS <- c("package", "given", "family", "email", "role", "orcid",
                      "ror_id", "comment")

# Share of current software and workflows packages the repository listing must
# hold before the one-time author crawl starts (2,443 of 2,446 on 2026-09-26).
BIOC_MIGRATION_LISTING_FLOOR <- 0.98

# Build reports, read at checkResults/<branch>/<repo>-LATEST/<file>.
BUILD_REPORT_BASE <- "https://bioconductor.org/checkResults"
BUILD_BRANCHES    <- c("release", "devel")
BUILD_REPOS       <- c("bioc", "data-experiment", "workflows")
BUILD_FILES       <- c(status      = "BUILD_STATUS_DB.txt",
                       index       = "index.html",
                       propagation = "PROPAGATION_STATUS_DB.txt")

# A report listing under this share of the previous report's packages is skipped.
BUILD_HEALTH_FLOOR <- 0.5

# Consecutive reports a node may be missing before its open rows close.
BUILD_NODE_GONE_AFTER <- 7L

# VIEWS fields kept on bioc_packages after views_has_readme, in schema order.
VIEWS_EXTRA_COLS <- c("package_status", "date_publication", "linking_to",
                      "enhances", "dependency_count", "author_text")

# Package checksums, read at <PACKAGES_BASE>/<release>/<repository>/src/contrib/PACKAGES.
PACKAGES_BASE  <- "https://bioconductor.org/packages"
CHECKSUM_REPOS <- unname(BIOC_REPO_PATHS)

# The checksums must never hold up the catalog: each file gets the item budget
# and a short timeout, and reading stops for the run after this many failures
# in a row or once this many seconds have passed. The rest waits a day.
CHECKSUM_HTTP_TIMEOUT_S <- 60
CHECKSUM_FAIL_STREAK    <- 3L
CHECKSUM_TIME_BUDGET_S  <- 600
