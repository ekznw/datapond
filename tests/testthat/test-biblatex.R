test_that("citation keys follow author, year, short title, and version", {
  vals <- list(
    title = "Vegetation map",
    citation_date = "2026-07-28",
    keyword_object = "vegetation",
    version = "0.2.0",
    folder_locked = 0L
  )

  key <- datapond:::generate_citation_key(
    vals = vals,
    org_df = data.frame(),
    authors_df = data.frame()
  )

  expect_identical(
    key,
    "org2026vm-020-a"
  )
  expect_true(endsWith(key, "-020-a"))

  edited_vals <- vals
  edited_vals$title <- "A substantially revised title"
  edited_vals$version <- "0.3.0"

  expect_identical(
    datapond:::generate_citation_key(
      vals = edited_vals,
      org_df = data.frame(),
      existing_key = key
    ),
    "org2026vm-030-a"
  )
})


test_that("version changes keep the descriptive key and duplicate suffix", {
  base_key <- "ekznw2026vm-010-a"

  locked <- datapond:::generate_citation_key(
    vals = list(
      version = "1.2.3",
      folder_locked = 1L
    ),
    org_df = data.frame(),
    existing_key = base_key
  )

  expect_identical(
    locked,
    "ekznw2026vm-123-a"
  )

  expect_identical(
    datapond:::generate_citation_key(
      vals = list(
        version = "1.2.3",
        folder_locked = 0L
      ),
      org_df = data.frame(),
      existing_key = locked
    ),
    "ekznw2026vm-123-a"
  )
})

test_that("personal authors and JabRef unwanted characters shape keys", {
  key <- datapond:::generate_citation_key(
    vals = list(title = "The wetland: map! of habitats?", citation_date = "2026-04-01",
                version = "1.2.3", citation_author_type = "person"),
    org_df = data.frame(),
    authors_df = data.frame(name_last = "OʹNeil:Smith!", stringsAsFactors = FALSE)
  )
  expect_identical(key, "oneilsmith2026wmh-123-a")
  expect_identical(datapond:::clean_citation_key("`ʹ:!;?^."), "")
})

test_that("bibliography refresh migrates keys and assigns alphabetic suffixes", {
  pond <- tempfile("biblatex-key-migration-")
  dir.create(pond)
  datapond:::init_db(pond)
  conn <- datapond:::get_conn(pond)
  DBI::dbExecute(conn, "INSERT INTO entry_tbl
    (title, citation_date, version, citation_key, lifecycle_status, folder_locked)
    VALUES ('Wetland map', '2026-07-28', '1.2.3', 'legacy_one', 'draft', 0),
           ('Wetland map', '2026-07-28', '1.2.3', 'legacy_two', 'draft', 0)")
  DBI::dbDisconnect(conn)

  refreshed <- datapond:::write_pond_bibliography(pond)
  expect_identical(refreshed$keys, c("org2026wm-123-a", "org2026wm-123-b"))
  expect_identical(refreshed$updated_keys, 2L)
  conn <- datapond:::get_conn(pond)
  expect_identical(DBI::dbGetQuery(conn,
    "SELECT citation_key FROM entry_tbl ORDER BY id")$citation_key,
    c("org2026wm-123-a", "org2026wm-123-b"))
  DBI::dbDisconnect(conn)
  expect_match(datapond:::dataset_biblatex_entry(2L, pond),
               "@dataset{org2026wm-123-b,", fixed = TRUE)
  expect_identical(datapond:::write_pond_bibliography(pond)$updated_keys, 0L)
})


test_that("BibLaTeX dataset entries preserve corporate authors", {
  record <- data.frame(
    citation_key = "ekznw_vegetation_a2b3",
    title = "KwaZulu-Natal vegetation & habitats",
    citation_date = "2026-07-28",
    version = "0.2.0",
    citation_author_type = "organisation",
    doi = "https://doi.org/10.1234/example",
    data_distribution_url =
      "https://example.org/data?id=10",
    abstract = "A test dataset.",
    stringsAsFactors = FALSE
  )

  orgs <- data.frame(
    organisation_name_full =
      "Ezemvelo KZN Wildlife",
    organisation_name_short =
      "EKZNW",
    organisation_department =
      "Biodiversity Research and Assessment",
    organisation_address =
      "Pietermaritzburg",
    stringsAsFactors = FALSE
  )

  entry <- datapond:::format_biblatex_dataset(
    record = record,
    org_df = orgs
  )

  expect_match(
    entry,
    "@dataset{ekznw_vegetation_a2b3,",
    fixed = TRUE
  )
  expect_match(
    entry,
    "author = {{Ezemvelo KZN Wildlife}}",
    fixed = TRUE
  )
  expect_match(
    entry,
    "title = {{KwaZulu-Natal vegetation \\& habitats}}",
    fixed = TRUE
  )
  expect_match(
    entry,
    "doi = {10.1234/example}",
    fixed = TRUE
  )
  expect_match(
    entry,
    paste0(
      "organization = {Ezemvelo KZN Wildlife, ",
      "Biodiversity Research and Assessment}"
    ),
    fixed = TRUE
  )
  expect_match(
    entry,
    paste0(
      "location = {Ezemvelo KZN Wildlife, ",
      "Biodiversity Research and Assessment, Pietermaritzburg}"
    ),
    fixed = TRUE
  )
})


test_that("suggested citations include the full organisation affiliation", {
  citation <- datapond:::generate_citation(
    vals = list(
      title = "Vegetation map",
      citation_date = "2026-08-17",
      version = "1.0.0"
    ),
    authors_df = data.frame(),
    org_df = data.frame(
      name = "Ezemvelo KwaZulu-Natal Wildlife",
      short = "Ezemvelo KZN Wildlife",
      department = "Biodiversity Research and Assessment",
      address = "Pietermaritzburg, South Africa",
      stringsAsFactors = FALSE
    ),
    style = "organisation"
  )

  expect_identical(
    citation,
    paste0(
      "Ezemvelo KZN Wildlife (2026). Vegetation map (Version 1.0.0). ",
      "Ezemvelo KwaZulu-Natal Wildlife, ",
      "Biodiversity Research and Assessment, ",
      "Pietermaritzburg, South Africa."
    )
  )
})


test_that("pond bibliography is rebuilt and tracks frozen keys", {
  pond <- tempfile(
    "biblatex-pond-"
  )

  dir.create(
    pond,
    recursive = TRUE,
    showWarnings = FALSE
  )

  datapond:::init_db(
    pond
  )

  conn <- datapond:::get_conn(
    pond
  )

  datapond:::ensure_columns(
    conn = conn,
    table = "entry_tbl",
    fields = c(
      "citation_author_type"
    ),
    types = c(
      citation_author_type = "TEXT"
    )
  )

  DBI::dbExecute(
    conn,
    "
    INSERT INTO organisation_tbl (
      organisation_name_full,
      organisation_name_short,
      organisation_code,
      organisation_address
    )
    VALUES (?, ?, ?, ?)
    ",
    params = list(
      "Ezemvelo KZN Wildlife",
      "EKZNW",
      "EKZNW",
      "Pietermaritzburg"
    )
  )

  DBI::dbExecute(
    conn,
    "
    INSERT INTO entry_tbl (
      title,
      citation_date,
      version,
      citation_key,
      citation_author_type,
      lifecycle_status,
      folder_locked
    )
    VALUES (?, ?, ?, ?, ?, ?, ?)
    ",
    params = list(
      "Test vegetation",
      "2026-07-28",
      "1.2.3",
      "ekznw_202607_veget_test_a2b3_v0_1_0",
      "organisation",
      "draft",
      0L
    )
  )

  dataset_id <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM entry_tbl LIMIT 1"
  )$id[1]

  organisation_id <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM organisation_tbl LIMIT 1"
  )$id[1]

  DBI::dbExecute(
    conn,
    "
    INSERT INTO dataset_organisation_tbl (
      dataset_id,
      organisation_id,
      role
    )
    VALUES (?, ?, ?)
    ",
    params = list(
      dataset_id,
      organisation_id,
      "owner"
    )
  )

  DBI::dbDisconnect(
    conn
  )

  result <- datapond:::write_pond_bibliography(
    pond
  )

  expect_identical(
    result$entries,
    1L
  )
  expect_true(
    file.exists(
      file.path(
        pond,
        "datapond.bib"
      )
    )
  )

  bibliography <- paste(
    readLines(
      result$path,
      warn = FALSE,
      encoding = "UTF-8"
    ),
    collapse = "\n"
  )

  expect_match(
    bibliography,
    "@dataset{ekznw2026tv-123-a,",
    fixed = TRUE
  )

  conn <- datapond:::get_conn(
    pond
  )

  DBI::dbExecute(
    conn,
    "
    UPDATE entry_tbl
    SET
      lifecycle_status = 'released',
      folder_locked = 1
    WHERE id = ?
    ",
    params = list(
      dataset_id
    )
  )

  DBI::dbDisconnect(
    conn
  )

  result <- datapond:::write_pond_bibliography(
    pond
  )

  expect_identical(
    result$keys,
    "ekznw2026tv-123-a"
  )
  expect_true(
    file.exists(
      paste0(
        result$path,
        ".bak"
      )
    )
  )
})


test_that("each frozen version keeps its own snapshot citation", {
  pond <- tempfile("biblatex-releases-")
  dir.create(pond)
  datapond:::init_db(pond)
  conn <- datapond:::get_conn(pond)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  datapond:::release_ensure_schema(conn)
  dataset_path <- file.path(pond, "dev", "dataset")
  dir.create(dataset_path, recursive = TRUE)

  DBI::dbExecute(conn, "INSERT INTO entry_tbl
    (uuid, title, citation_date, version, citation_key, lifecycle_status,
     folder_locked, dataset_path, data_path)
    VALUES ('dataset-uuid', 'First title', '2026-01-15', '1.0.0',
            'org_202601_data_first_a2b3', 'draft', 0, ?, ?)",
    params = list(dataset_path, dataset_path))
  dataset_id <- DBI::dbGetQuery(conn, "SELECT id FROM entry_tbl")$id[1]
  DBI::dbExecute(conn, "INSERT INTO organisation_tbl
    (organisation_name_full, organisation_name_short, organisation_code)
    VALUES ('First publisher', 'First', 'ORG')")
  organisation_id <- DBI::dbGetQuery(conn, "SELECT id FROM organisation_tbl")$id[1]
  DBI::dbExecute(conn, "INSERT INTO dataset_organisation_tbl
    (dataset_id, organisation_id, role) VALUES (?, ?, 'owner')",
    params = list(dataset_id, organisation_id))

  save_release <- function(id, version, frozen_at) {
    private <- datapond:::release_private(pond, id)
    dir.create(private, recursive = TRUE)
    snapshot <- file.path(private, "snapshot.sqlite")
    payload <- datapond:::release_payload(conn, dataset_id, pond, 1L)
    datapond:::write_dataset_transfer_database(payload, snapshot)
    DBI::dbExecute(conn, "INSERT INTO dataset_release_tbl
      (release_id, dataset_id, dataset_uuid, version, frozen_at,
       frozen_by_user_id, notes, relative_path, zip_sha256,
       manifest_sha256, snapshot_sha256, baseline_hash,
       source_manifest_sha256, state)
      VALUES (?, ?, 'dataset-uuid', ?, ?, 1, '', ?, '', '', ?, '', '', 'frozen')",
      params = list(id, dataset_id, version, frozen_at,
                    paste0("arc/releases/", id), datapond:::release_sha(snapshot)))
  }

  save_release("release-one", "1.0.0", "2026-02-01T10:00:00Z")
  DBI::dbExecute(conn, "UPDATE organisation_tbl
    SET organisation_name_full='Second publisher' WHERE id=?",
    params = list(organisation_id))
  DBI::dbExecute(conn, "UPDATE entry_tbl SET title='Second title',
    citation_date='2026-04-10', version='2.0.0' WHERE id=?",
    params = list(dataset_id))
  save_release("release-two", "2.0.0", "2026-04-20T10:00:00Z")
  DBI::dbExecute(conn, "UPDATE entry_tbl SET title='Draft title',
    citation_date='2026-06-01', version='3.0.0' WHERE id=?",
    params = list(dataset_id))

  result <- datapond:::write_pond_bibliography(pond)
  bibliography <- paste(readLines(result$path, warn = FALSE), collapse = "\n")
  expect_identical(result$entries, 3L)
  expect_identical(result$keys, c(
    "org2026dt-300-a",
    "org2026ft-100-a",
    "org2026st-200-a"
  ))
  expect_match(bibliography, "title = {{First title}}", fixed = TRUE)
  expect_match(bibliography, "author = {{First publisher}}", fixed = TRUE)
  expect_match(bibliography, "date = {2026-01-15}", fixed = TRUE)
  expect_match(bibliography, "version = {1.0.0}", fixed = TRUE)
  expect_match(bibliography, "title = {{Second title}}", fixed = TRUE)
  expect_match(bibliography, "author = {{Second publisher}}", fixed = TRUE)
  expect_match(bibliography, "date = {2026-04-10}", fixed = TRUE)
  expect_match(bibliography, "version = {2.0.0}", fixed = TRUE)
  expect_match(bibliography, "title = {{Draft title}}", fixed = TRUE)
  expect_match(bibliography, "note = {Frozen 2026-02-01; release ID release-one}", fixed = TRUE)

  DBI::dbExecute(conn, "UPDATE entry_tbl SET lifecycle_status='archived',
    folder_locked=1 WHERE id=?", params = list(dataset_id))
  archived <- datapond:::write_pond_bibliography(pond)
  expect_identical(archived$entries, 2L)
  expect_false(anyDuplicated(archived$keys) > 0L)
})
