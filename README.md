# bioconductor-metadata

Metadata for Bioconductor packages, software, annotation, experiment and workflow
packages alike: title, authors, license, dependencies, the releases each package has
been in, vignettes, checksums, and the results of Bioconductor's daily builds. It is
read from bioconductor.org (the VIEWS files, `config.yaml`, the build reports and
the `PACKAGES` files) and from the release branches on `github.com/bioc`. The result
is one SQLite database, `bioconductor-metadata.db` (about 60 MB, not compressed), updated daily.

## Get the data

```sh
gh release download current --repo r-observatory/bioconductor-metadata --pattern bioconductor-metadata.db
```

```r
options(timeout = 600)  # R stops a download after 60 seconds otherwise
download.file(
  "https://github.com/r-observatory/bioconductor-metadata/releases/download/current/bioconductor-metadata.db",
  "bioconductor-metadata.db", mode = "wb"
)
library(DBI)
con <- dbConnect(RSQLite::SQLite(), "bioconductor-metadata.db")

# The software packages in the current release
dbGetQuery(con, "
  SELECT name, version, title, first_release
  FROM bioc_packages
  WHERE in_current = 1 AND category = 'software'
  ORDER BY name
")

# Errors in the current release's builds and checks now
dbGetQuery(con, "
  SELECT h.package, h.node, h.stage, h.status, h.first_seen
  FROM bioc_build_status_history h
  WHERE h.ended_on IS NULL AND h.status = 'ERROR'
    AND h.bioc_version = (SELECT version FROM bioc_releases ORDER BY seq DESC LIMIT 1)
  ORDER BY h.package
")
dbDisconnect(con)
```

```python
import sqlite3
import urllib.request

urllib.request.urlretrieve(
    "https://github.com/r-observatory/bioconductor-metadata/releases/download/current/bioconductor-metadata.db",
    "bioconductor-metadata.db",
)
con = sqlite3.connect("bioconductor-metadata.db")
print(con.execute(
    "SELECT category, COUNT(*) FROM bioc_packages WHERE in_current = 1 GROUP BY category"
).fetchall())
con.close()
```

For Bioconductor's data together with the other R Observatory sources, use
[r-observatory/data](https://github.com/r-observatory/data) or the site,
[observe.rstats.dev](https://observe.rstats.dev).

## Tables

| Table | One row per | Key |
|---|---|---|
| `bioc_packages` | package, past ones included, with the first and last release it was in | `name` |
| `bioc_authors` | person credited by a package | none |
| `bioc_releases` | Bioconductor release, with its date and R version | `version` |
| `bioc_vignettes` | vignette of a package in the current release | `package`, `seq` |
| `bioc_view_edges` | parent and child term of biocViews in a release | none |
| `bioc_names_all` | package name ever seen, `live` or `archived` | `name_lower` |
| `bioc_build_reports` | build report read | `bioc_version`, `repo`, `report_at` |
| `bioc_build_status_history` | time a status held, per package, node and stage | `package`, `bioc_version`, `repo`, `node`, `stage`, `episode_seq` |
| `bioc_views_history` | time a value held, per package and VIEWS field | `package`, `field`, `episode_seq` |
| `bioc_package_checksums` | package in a release, with its version and MD5 | `release`, `repository`, `package` |
| `data_dictionary` | table or column, with what it means | `table_name`, `column_name` |

## What to know before you use it

- For the packages in Bioconductor now, use `in_current = 1`. `in_devel = 1` marks the
  packages in Bioconductor's version in development, which becomes the next release. On
  2026-12-27 it had all but 59 of the 3,922 packages in the current release. Most packages
  that are new in it have no row yet: that was so for 28 of 30.
- In databases made in December 2026 and earlier, `in_devel = 1` can mean no more than
  that the repository has a branch called `devel` or `master`, which is also true of
  over 800 packages that left.
- Packages that left before July 2026 have an empty `category`.
- `first_release` and `last_release` come from the release branches on
  `github.com/bioc`. Annotation packages have no repository there, so most of them have
  neither, and the same goes for a few experiment packages.
- Releases are text, and as text `3.10` sorts before `3.9`. Use `seq` in
  `bioc_releases` for their order.
- Bioconductor keeps only its latest build reports, so the build history begins on
  2026-09-29, and `bioc_views_history` on 2026-09-30.
- `bioc_vignettes` covers the current release only, `bioc_package_checksums` releases
  from 2.10 on, and `bioc_view_edges` releases from 1.8 on.
- `bioc_authors` has only packages whose `Authors@R` field could be read: 1,881 of the
  3,922 packages in the current release have no row (2026-12-24). Of these, 906 have no
  repository on `github.com/bioc`, as most annotation packages, so the field was never
  read; the others do not have it, or it could not be read. For all of them, use the plain
  `author_text` in `bioc_packages`.

## Updates

A run starts every day at 06:00 UTC and replaces the files on the rolling `current`
release about ten minutes later. A second one at 11:00 UTC steps in only when the day
has no successful run yet. There are no dated copies. To see how fresh the data is,
read `generated_at` in
[manifest.json](https://github.com/r-observatory/bioconductor-metadata/releases/download/current/manifest.json),
which also lists the build reports read, the rows per table and the size and sha256 of the database.

## Build reports and VIEWS history

Bioconductor keeps only the latest build report of each build and overwrites VIEWS in place, so each daily run reads the release and devel reports (software, data-experiment and workflows) and keeps what they and VIEWS say as episodes.

- `bioc_build_reports`: one row per report read, keyed by BioC version, repository and report time (the report's snapshot time, else the status file's Last-Modified), with `outcome` `applied` or `skipped_floor`.
- `bioc_build_status_history`: one episode per package, node and stage while its status holds, with the propagation status (stage `propagate`) and the reason given with a NO. A status of NA means the node had no result that day and is never stored; a node missing from seven reports in a row closes its rows as `gone`, and a BioC version no longer served closes as `retired`.
- `bioc_views_history`: one episode per package and VIEWS field (Version, Date/Publication, PackageStatus, `source.ver`, `win.binary.ver` and every `mac.binary*.ver` field), timed by each VIEWS file's Last-Modified.

`first_seen_exact = 0` marks an episode that was already open in the first report or VIEWS file read, so its real start is earlier. `bioc_packages` also carries `package_status`, `date_publication`, `linking_to`, `enhances`, `dependency_count` and `author_text` from VIEWS.

A report that cannot be read fails the run after the catalog is published, so the catch-up run reads it again. The exception is a BioC version none of whose reports has been read yet: when its status file is missing (HTTP 404), as devel's workflows report was for two days after the 3.24 release, the run notes the report as not published yet and passes.

The raw release VIEWS files and the build status and propagation files are committed to the `upstream-archive` branch of this repository whenever their bytes change. They are the files bioconductor.org publishes, maintainer email addresses included.

`in_devel` follows the VIEWS files of the version in development. When one of them cannot be read, lists no package, or lists under 80% of the packages the current release has in that category, every package keeps the value it had, the run prints a warning, and `devel_read` in `manifest.json` is `false`. The next run tries again. In the days after a release this keeps the packages of the finished version at 1 until the lists of the new one are complete.

The run stops when the `current` release exists but its manifest or database cannot be downloaded or read, or the database holds fewer packages than its manifest counts, so the history is never restarted by accident. The `bootstrap` input of the update workflow is the way past an unreadable prior: it crawls every repository and starts the catalog and its history over.

A run that publishes replaces the database and the manifest on the `current` release one at a time: the file is uploaded under a temporary name, the upload's size and SHA-256 are checked against the local file, the old asset is deleted and the upload is renamed. A run that stops between the delete and the rename leaves the upload on the release and prints the `gh api` command that renames it.

## Package checksums

`bioc_package_checksums` holds one row per release, repository and package with the `Version` and `MD5sum` given in that release's `PACKAGES` file, read from `https://bioconductor.org/packages/<release>/<repository>/src/contrib/PACKAGES` for the `bioc`, `data/annotation`, `data/experiment` and `workflows` repositories. An entry without a version or checksum is left out.

Every release in `bioc_releases` is read, and devel under its version number. A release that is neither current nor devel no longer changes, so each of its repositories is read once and kept; the current release and devel are read on every run and their rows replaced. A repository a release does not have (HTTP 404) is skipped and listed under `checksums.missing` in the manifest, which also counts the releases and repositories read and the rows.

The checksums never stop or hold up the catalog. A failed read keeps that repository's earlier rows, and after three failures in a row or ten minutes of reading the rest waits for the next run.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.
