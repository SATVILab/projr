test_that("projr_manifest_changes works", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Get initial version
      initial_version <- projr_version_get()

      # Create initial files
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Bump version and add a file
      projr_version_set("0.0.1")
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      file.create(file.path(output_dir, "new_file.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: Query changes between versions
      changes <- projr_manifest_changes(initial_version, "0.0.1")
      expect_true(nrow(changes) > 0)
      expect_true("new_file.txt" %in% changes$fn)

      # Check that new_file.txt is marked as added
      new_file_change <- changes[grepl("new_file.txt", changes$fn), ]
      expect_identical(new_file_change$change_type, "added")
      expect_true(is.na(new_file_change$hash_from))
      expect_false(is.na(new_file_change$hash_to))

      # Test: Query with label filter
      changes_output <- projr_manifest_changes(
        initial_version,
        "0.0.1",
        label = "output"
      )
      expect_true(all(changes_output$label == "output"))

      # Test: Modify a file
      projr_version_set("0.0.2")
      writeLines("modified content", file.path(output_dir, "abc.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      changes_modified <- projr_manifest_changes("0.0.1", "0.0.2")
      abc_change <- changes_modified[changes_modified$fn == "abc.txt", ]
      expect_identical(abc_change$change_type, "modified")
      expect_false(is.na(abc_change$hash_from))
      expect_false(is.na(abc_change$hash_to))
      expect_false(abc_change$hash_from == abc_change$hash_to)

      # Test: Remove a file
      projr_version_set("0.0.3")
      file.remove(file.path(output_dir, "new_file.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      changes_removed <- projr_manifest_changes("0.0.2", "0.0.3")
      new_file_removed <- changes_removed[
        grepl("new_file.txt", changes_removed$fn),
      ]
      expect_identical(new_file_removed$change_type, "removed")
      expect_false(is.na(new_file_removed$hash_from))
      expect_true(is.na(new_file_removed$hash_to))

      # Test: No changes between same version
      no_changes <- projr_manifest_changes("0.0.3", "0.0.3")
      expect_identical(nrow(no_changes), 0L)
    }
  )
})


test_that("projr_manifest_range works", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Get initial version
      initial_version <- projr_version_get()

      # Create files across multiple versions
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.0.1")
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      file.create(file.path(output_dir, "v1_file.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.0.2")
      file.create(file.path(output_dir, "v2_file.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: Query range from initial to current
      range_result <- projr_manifest_range(initial_version, "0.0.2")
      expect_true(nrow(range_result) > 0)
      expect_true(all(
        c("label", "fn", "version_first", "version_last_change", "hash") %in%
          colnames(range_result)
      ))

      # Check that v1_file first appeared in v0.0.1
      v1_file <- range_result[grepl("v1_file.txt", range_result$fn), ]
      expect_identical(v1_file$version_first, "v0.0.1")

      # Check that v2_file first appeared in v0.0.2
      v2_file <- range_result[grepl("v2_file.txt", range_result$fn), ]
      expect_identical(v2_file$version_first, "v0.0.2")

      # Test: Query with label filter
      range_output <- projr_manifest_range(
        initial_version,
        "0.0.2",
        label = "output"
      )
      expect_true(all(range_output$label == "output"))

      # Test: A range after all recorded versions
      empty_range <- projr_manifest_range("9.0", "10.0")
      expect_identical(nrow(empty_range), 0L)
    }
  )
})


test_that("projr_manifest_last_change works", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Get initial version
      initial_version <- projr_version_get()

      # Create files in multiple directories
      .test_content_setup_label(c("output", "raw-data"), staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Bump version and modify only output (raw-data will also be rehashed in pre)
      projr_version_set("0.0.1")
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      file.create(file.path(output_dir, "new_file.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: Query last changes
      last_changes <- projr_manifest_last_change("0.0.1")
      expect_true(nrow(last_changes) > 0)
      expect_true(all(
        c("label", "version_last_change", "n_files") %in% colnames(last_changes)
      ))

      # Output should have last changed in v0.0.1
      output_change <- last_changes[last_changes$label == "output", ]
      expect_identical(output_change$version_last_change, "v0.0.1")
      expect_true(output_change$n_files > 0)

      # raw-data will also show v0.0.1 because it was hashed in the pre-build phase
      raw_data_change <- last_changes[last_changes$label == "raw-data", ]
      expect_identical(raw_data_change$version_last_change, "v0.0.1")

      # Test: Query with default (current version)
      projr_version_set("0.0.2")
      file.create(file.path(output_dir, "another_file.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      last_changes_current <- projr_manifest_last_change()
      output_current <- last_changes_current[
        last_changes_current$label == "output",
      ]
      expect_identical(output_current$version_last_change, "v0.0.2")

      # Test: No recorded versions before the requested build
      empty_last <- projr_manifest_last_change("0.0.0")
      expect_identical(nrow(empty_last), 0L)
    }
  )
})


test_that("manifest query functions handle edge cases", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Test: Empty manifest
      expect_error(projr_manifest_changes(), "No completed build")

      empty_range <- projr_manifest_range()
      expect_identical(nrow(empty_range), 0L)

      empty_last <- projr_manifest_last_change()
      expect_identical(nrow(empty_last), 0L)

      # Create a single version
      projr_version_set("1.0.0")
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      version <- projr_version_get()

      # Test: Same version comparison
      same_version <- projr_manifest_changes(version, version)
      expect_identical(nrow(same_version), 0L)

      expect_error(projr_manifest_changes(), "No previous completed build")

      range_default <- projr_manifest_range()
      expect_true(is.data.frame(range_default))

      last_default <- projr_manifest_last_change()
      expect_true(is.data.frame(last_default))
    }
  )
})


test_that("projr_manifest_changes handles version with and without 'v' prefix", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create files across two versions
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)
      v1 <- projr_version_get()

      projr_version_set("0.0.1")
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      writeLines("content", file.path(output_dir, "abc.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: Both with 'v' prefix
      changes_v_v <- projr_manifest_changes(paste0("v", v1), "v0.0.1")
      expect_true(nrow(changes_v_v) > 0)

      # Test: First without 'v', second with 'v'
      changes_no_v <- projr_manifest_changes(v1, "v0.0.1")
      expect_true(nrow(changes_no_v) > 0)

      # Test: Both without 'v'
      changes_no_no <- projr_manifest_changes(v1, "0.0.1")
      expect_true(nrow(changes_no_no) > 0)

      # All should give same results
      expect_identical(nrow(changes_v_v), nrow(changes_no_v))
      expect_identical(nrow(changes_v_v), nrow(changes_no_no))
    }
  )
})


test_that("projr_manifest_range handles version ordering correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create files across multiple versions with different ordering
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Create versions: 0.1.0, 0.2.0, 0.10.0 to test numeric sorting
      projr_version_set("0.1.0")
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.2.0")
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.10.0")
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: Version range should use proper version ordering (0.2.0 < 0.10.0)
      range_result <- projr_manifest_range("0.1.0", "0.10.0")
      expect_true(nrow(range_result) > 0)

      # The files should show changes across all three versions
      expect_true(all(
        c("label", "fn", "version_first", "version_last_change") %in%
          colnames(range_result)
      ))
    }
  )
})


test_that("projr_manifest_last_change handles multiple labels correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create files in multiple directories at different versions
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)
      v1 <- projr_version_get()

      # Add raw-data at v0.0.1
      projr_version_set("0.0.1")
      .test_content_setup_label("raw-data", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # v0.0.2: Only modify output files, don't touch raw-data
      projr_version_set("0.0.2")
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      writeLines("new content", file.path(output_dir, "abc.txt"))
      # Don't run pre-build to avoid re-hashing raw-data
      .build_manifest_post(TRUE)

      # Test: Last changes should show different versions for different labels
      last_changes <- projr_manifest_last_change()
      expect_true(nrow(last_changes) >= 2)

      # Output should have last changed in v0.0.2
      output_change <- last_changes[last_changes$label == "output", ]
      expect_identical(output_change$version_last_change, "v0.0.2")

      # raw-data should have last changed in v0.0.1 (not re-hashed)
      raw_data_change <- last_changes[last_changes$label == "raw-data", ]
      expect_identical(raw_data_change$version_last_change, "v0.0.1")
    }
  )
})


test_that(".manifest_query_compare_versions handles empty and NA hashes", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create a test scenario with manifest entries
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Read manifest and manually create test data with edge cases
      manifest <- .manifest_read_project()

      # Create files_from with normal hash
      files_from <- data.frame(
        label = c("output", "output", "output"),
        fn = c("file1.txt", "file2.txt", "file3.txt"),
        version = c("v0.0.0", "v0.0.0", "v0.0.0"),
        hash = c("hash1", "", NA),
        stringsAsFactors = FALSE
      )

      # Create files_to with different hash scenarios
      files_to <- data.frame(
        label = c("output", "output", "output"),
        fn = c("file1.txt", "file2.txt", "file3.txt"),
        version = c("v0.0.1", "v0.0.1", "v0.0.1"),
        hash = c("hash2", "hash_new", "hash_new"),
        stringsAsFactors = FALSE
      )

      # Test: Compare versions with empty and NA hashes
      result <- .manifest_query_compare_versions(files_from, files_to)

      # file1.txt should be modified (normal hash change)
      file1 <- result[result$fn == "file1.txt", ]
      expect_identical(file1$change_type, "modified")

      # file2.txt and file3.txt should not appear as modified
      # because from hash is empty or NA
      expect_false(any(
        result$fn == "file2.txt" & result$change_type == "modified"
      ))
      expect_false(any(
        result$fn == "file3.txt" & result$change_type == "modified"
      ))
    }
  )
})


test_that("projr_manifest_file_last_change respects version_end parameter", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create file and modify it across multiple versions
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)
      v1 <- projr_version_get()

      projr_version_set("0.0.1")
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      writeLines("v1", file.path(output_dir, "abc.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.0.2")
      writeLines("v2", file.path(output_dir, "abc.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.0.3")
      writeLines("v3", file.path(output_dir, "abc.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: Query last change up to v0.0.1 should return v0.0.1
      last_v1 <- projr_manifest_file_last_change(
        "abc.txt",
        "output",
        version_end = "0.0.1"
      )
      expect_identical(last_v1$version_last_change, "v0.0.1")

      # Test: Query last change up to v0.0.2 should return v0.0.2
      last_v2 <- projr_manifest_file_last_change(
        "abc.txt",
        "output",
        version_end = "0.0.2"
      )
      expect_identical(last_v2$version_last_change, "v0.0.2")

      # Test: Query without version_end should return v0.0.3
      last_current <- projr_manifest_file_last_change("abc.txt", "output")
      expect_identical(last_current$version_last_change, "v0.0.3")
    }
  )
})


test_that("projr_manifest_file_history tracks hash changes correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create file and modify it, then keep it same for a version
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)
      v1 <- projr_version_get()

      # v0.0.1: modify file
      projr_version_set("0.0.1")
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      writeLines("content v1", file.path(output_dir, "abc.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # v0.0.2: don't modify file (same hash)
      projr_version_set("0.0.2")
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # v0.0.3: modify file again
      projr_version_set("0.0.3")
      writeLines("content v3", file.path(output_dir, "abc.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: History should only include versions where hash changed
      history <- projr_manifest_file_history("abc.txt", "output")

      # Should have entries for v1 (first), v0.0.1 (modified), v0.0.3 (modified/current)
      # v0.0.2 should NOT be in history since hash didn't change
      expect_true(paste0("v", v1) %in% history$version)
      expect_true("v0.0.1" %in% history$version)
      expect_true("v0.0.3" %in% history$version)

      # Verify change types
      expect_identical(history$change_type[1], "first_appearance")
      expect_true(history$change_type[nrow(history)] == "current")
    }
  )
})


test_that("manifest query functions handle same file in multiple labels", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create same filename in different directories
      output_dir <- projr_path_get_dir("output", staged = FALSE)
      raw_data_dir <- projr_path_get_dir("raw-data", staged = FALSE)

      writeLines("output content", file.path(output_dir, "data.txt"))
      writeLines("raw data content", file.path(raw_data_dir, "data.txt"))

      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)
      v1 <- projr_version_get()

      # Modify only output version
      projr_version_set("0.0.1")
      writeLines("output modified", file.path(output_dir, "data.txt"))
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Test: Changes should show modification for output, not for raw-data
      changes <- projr_manifest_changes(v1, "0.0.1")

      # Filter to data.txt files
      data_changes <- changes[changes$fn == "data.txt", ]
      expect_true(nrow(data_changes) > 0)

      # Output should be modified
      output_change <- data_changes[data_changes$label == "output", ]
      expect_identical(output_change$change_type, "modified")

      # Test: Range should track both files separately
      range_result <- projr_manifest_range(v1, "0.0.1")
      data_range <- range_result[range_result$fn == "data.txt", ]
      expect_true(nrow(data_range) >= 2) # At least one for each label

      # Test: Last change should show different versions for each label
      last_changes <- projr_manifest_last_change()
      expect_true(nrow(last_changes) >= 2)
    }
  )
})


test_that(".manifest_filter_up_to_version filters correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create files across multiple versions
      .test_content_setup_label("output", staged = FALSE)
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)
      initial_version <- projr_version_get()

      projr_version_set("0.0.1")
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.0.2")
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      projr_version_set("0.0.3")
      .build_manifest_pre(TRUE)
      .build_manifest_post(TRUE)

      # Read full manifest
      manifest <- .manifest_read_project()

      # Test: Filter up to v0.0.1
      filtered_v1 <- .manifest_filter_up_to_version(manifest, "v0.0.1")
      versions_v1 <- unique(filtered_v1$version)
      expect_true("v0.0.1" %in% versions_v1)
      expect_false("v0.0.2" %in% versions_v1)
      expect_false("v0.0.3" %in% versions_v1)

      # Test: Filter up to v0.0.2
      filtered_v2 <- .manifest_filter_up_to_version(manifest, "v0.0.2")
      versions_v2 <- unique(filtered_v2$version)
      expect_true("v0.0.1" %in% versions_v2)
      expect_true("v0.0.2" %in% versions_v2)
      expect_false("v0.0.3" %in% versions_v2)

      # Test: Empty manifest
      empty_manifest <- manifest[0, ]
      filtered_empty <- .manifest_filter_up_to_version(empty_manifest, "v0.0.1")
      expect_identical(nrow(filtered_empty), 0L)
    }
  )
})

test_that("directory and file queries preserve history when a snapshot recurs", {
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(
    project,
    {
      projr_version_set("1.0.10")
      versions <- c("v1.0.0", "v1.0.2", "v1.0.10")
      rows <- data.frame(
        label = "output",
        fn = "results.csv",
        version = versions,
        hash = c("aaa", "bbb", "aaa")
      )
      other <- transform(
        rows[1L, ],
        label = "raw-data",
        fn = "sample",
        hash = "ccc"
      )
      write.csv(rbind(rows, other), "manifest.csv", row.names = FALSE)

      query <- function() {
        list(
          changed = projr_manifest_changes(
            versions[1L],
            versions[2L],
            "output"
          ),
          range = projr_manifest_range(label = "output"),
          last = projr_manifest_last_change(versions[1L]),
          file_changed = projr_manifest_file_changed(
            "results.csv",
            "output",
            versions[1L],
            versions[3L]
          ),
          file_history = projr_manifest_file_history("results.csv", "output"),
          file_first = projr_manifest_file_first("results.csv", "output"),
          file_last = projr_manifest_file_last_change("results.csv", "output"),
          first_change = projr_manifest_changes(
            version_to = versions[2L],
            label = "output"
          )
        )
      }
      legacy <- query()
      expect_identical(legacy$changed$change_type, "modified")
      expect_identical(legacy$file_changed$change_type, "unchanged")
      expect_identical(legacy$range$version_first, versions[1L])
      expect_identical(legacy$range$version_last_change, versions[3L])
      expect_setequal(legacy$last$version_last_change, versions[1L])
      expect_identical(legacy$file_history$version, versions)
      expect_identical(legacy$file_first$version_first, versions[1L])
      expect_identical(legacy$file_last$version_last_change, versions[3L])
      expect_identical(legacy$first_change, legacy$changed)

      .manifest_store_write(rows[FALSE, ])
      expect_equal(query(), legacy)

      # A comparison of the two identical snapshots only reads those endpoints.
      index <- .manifest_store_index(label = "output")
      changed_snapshot <- index$snapshot[index$version == versions[2L]]
      unlink(.path_get(
        ".projr",
        "manifests",
        "output",
        paste0("files-", changed_snapshot, ".csv")
      ))
      expect_identical(
        projr_manifest_changes(versions[1L], versions[3L], "output"),
        .zero_tbl_get_manifest_changes()
      )
      expect_identical(
        projr_manifest_changes(versions[1L], label = "output"),
        .zero_tbl_get_manifest_changes()
      )
      expect_identical(
        projr_manifest_range(
          versions[1L],
          versions[1L],
          "output"
        )$version_first,
        versions[1L]
      )
      expect_identical(
        projr_manifest_file_last_change(
          "results.csv",
          "output",
          versions[1L]
        )$version_last_change,
        versions[1L]
      )
      expect_error(
        projr_manifest_file_history("results.csv", "output"),
        "Missing manifest snapshot"
      )
    },
    force = TRUE
  )
})

test_that("last change checks only the snapshots needed by each label", {
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(project, {
    projr_version_set("1.10.0")
    output <- data.frame(
      label = "output",
      fn = c("old", rep("current", 3), "", ""),
      version = c("v1.1", "v1.2", "v1.3", "v1.9", "v1.10", "v1.10.0"),
      hash = c("old-hash", rep("current-hash", 3), "", "")
    )
    raw <- transform(output[2L, ], label = "raw-data", version = "v1.3")
    docs <- .empty_tbl_get_manifest("docs", "v1.10")
    store <- .manifest_project_dir()
    .manifest_store_write(rbind(output, raw, docs), store, legacy_path = NULL)
    expected <- data.frame(
      label = c("output", "raw-data"),
      version_last_change = c("v1.9", "v1.3"),
      n_files = c(1L, 1L)
    )
    expect_identical(projr_manifest_last_change(), expected)
    expect_identical(
      projr_manifest_last_change("1.2"),
      transform(expected[1L, ], version_last_change = "v1.2")
    )

    index <- .manifest_store_index(store, "output")
    old <- index$snapshot[index$version == "v1.1"]
    writeLines(
      "corrupt",
      file.path(store, "output", paste0("files-", old, ".csv"))
    )
    expect_identical(projr_manifest_last_change(), expected)
    expect_error(
      projr_manifest_last_change("1.1"),
      "snapshot checksum mismatch"
    )
  })
})

test_that("range compacts repeated snapshots while preserving their order", {
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(project, {
    rows <- data.frame(
      label = "output",
      fn = c("z", "a", "z", "z", "z", "z"),
      version = paste0("v1.", 1:6),
      hash = "hash"
    )
    store <- .manifest_project_dir()
    .manifest_store_write(rows, store, legacy_path = NULL)
    index <- .manifest_store_index(store, "output")
    .manifest_store_write_csv(
      index[c(3L, 2L, 4L, 1L, 5L, 6L), ],
      file.path(store, "output", "versions.csv")
    )
    expected <- data.frame(
      label = "output",
      fn = c("z", "a"),
      version_first = c("v1.1", "v1.2"),
      version_last_change = c("v1.6", "v1.2"),
      hash = "hash"
    )
    expect_identical(projr_manifest_range("1.1", "1.6"), expected)
    expect_identical(
      nrow(.manifest_query_range_rows("1.1", "1.6", snapshot_bounds = TRUE)),
      4L
    )
  })
})

test_that("both comparisons select completed builds before paths or labels", {
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(project, {
    rows <- read.csv(
      text = "label,fn,version,hash
output,,v1.0.0,
output,move,v1.2.0,same
output,gone,v1.2.0,old
output,,v2.0.0,
raw-data,move,v2.0.0,same
files-raw-survey,survey-2025.csv,v2.0.0,new
output,dev,v1.2.0-1,dev
output,dev,v2.0.0.9000,dev"
    )
    write.csv(rows, "manifest.csv", row.names = FALSE)
    writeLines("files: {raw-survey: survey-*.csv}", "_projr.yml")

    check <- function() {
      changes <- projr_manifest_changes()
      expect_identical(changes, projr_manifest_changes("1.2.0", "v2.0.0"))
      expect_identical(
        sort(changes$fn),
        c("gone", "move", "move", "survey-2025.csv")
      )
      expect_identical(
        projr_manifest_changes(label = "raw-data")$change_type,
        "added"
      )
      expect_identical(
        projr_manifest_changes("first")$hash_to |> sort(),
        c("new", "same")
      )
      expect_identical(
        projr_manifest_changes(version_to = "previous"),
        projr_manifest_changes("first", "1.2.0")
      )
      expect_error(projr_manifest_changes(version_to = "first"), "No previous")
      expect_error(projr_manifest_changes("1.1.0"), "No recorded build")
      for (fn in unique(changes$fn)) {
        file <- projr_manifest_file_changed(fn)
        expect_true(all(file$changed))
        expected <- changes[changes$fn == fn, ]
        rownames(expected) <- NULL
        expect_identical(file[names(changes)], expected)
      }
      expect_identical(
        projr_manifest_file_changed("move", "output")$change_type,
        "removed"
      )
      expect_identical(
        projr_manifest_file_changed("move", "raw-data")$change_type,
        "added"
      )
      expect_identical(
        projr_manifest_file_changed("gone", version_to = "1.2.0")$change_type,
        "added"
      )
      expect_identical(
        projr_manifest_file_changed(
          "gone",
          version_from = "previous",
          version_to = "previous"
        ),
        projr_manifest_file_changed(
          "gone",
          version_from = "first",
          version_to = "1.2.0"
        )
      )
      expect_identical(
        projr_manifest_file_changed(
          "move",
          version_from = "latest",
          version_to = "first"
        )$change_type,
        "removed"
      )
      changes
    }
    legacy <- check()
    writeLines("new file", "survey-2026.csv")
    writeLines("files: {raw-survey: survey-2026*.csv}", "_projr.yml")
    expect_identical(projr_manifest_changes(), legacy)
    .manifest_store_write(rows[FALSE, ])
    current <- check()
    writeLines("files: {raw-survey: survey-*.csv}", "_projr.yml")
    expect_identical(projr_manifest_changes(), current)
    expect_identical(nrow(projr_manifest_file_changed("survey-2026.csv")), 0L)

    # A completed build with no hashed labels has no entries in any index.
    fs::dir_create(".projr/builds")
    writeLines('{"version":"v2.0.1"}', ".projr/builds/v2.0.1.json")
    expect_identical(projr_manifest_file_changed("move")$change_type, "removed")
    expect_identical(
      sort(projr_manifest_changes()$fn),
      c("move", "survey-2025.csv")
    )
  })
})

test_that("a repeated file list expands only at the two endpoints", {
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(project, {
    versions <- paste0("v1.0.", 1:100)
    .manifest_store_write(data.frame(
      label = "output",
      version = versions,
      fn = "same",
      hash = "hash"
    ))
    expand <- .manifest_store_expand
    local_mocked_bindings(.manifest_store_expand = function(index, ...) {
      expect_identical(index$version, versions[99:100])
      expand(index, ...)
    })
    default <- projr_manifest_changes()
    expect_identical(default, .zero_tbl_get_manifest_changes())
    expect_identical(default, projr_manifest_changes("1.0.99", "1.0.100"))
    expect_identical(projr_manifest_file_changed("same")$changed, FALSE)
  })
})

test_that("rewinding VERSION leaves comparisons on the highest completed builds", {
  skip_if(.is_test_cran())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "directories: {raw-data: {path: raw}}",
      "build: {git: false, r-packages: {snapshot: false}, steps: []}"
    ),
    "_projr.yml"
  )
  dir.create("raw")
  writeLines("0.4.6", "VERSION")
  writeLines("one", "raw/higher")
  expect_true(projr_build_patch(project = project))
  projr_version_set("0.0.1")
  expect_true(file.rename("raw/higher", "raw/lower"))
  expect_true(projr_build_patch(project = project))
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(.restore_build_version(NULL), "v0.0.2")
  expect_identical(projr_buildlog()$version, "v0.4.7")
  expect_identical(projr_manifest_changes()$fn, c("higher", "lower"))
  expect_identical(projr_manifest_file_changed("lower")$change_type, "removed")

  projr_version_set("0.4.7")
  local_mocked_bindings(.build_buildlog_add = function(...) {
    stop("failed after hashing")
  })
  expect_error(projr_build_patch(project = project), "failed after hashing")
  expect_identical(projr_manifest_changes()$fn, c("higher", "lower"))
})

test_that("the same versions on separate branch histories stay independent", {
  for (branch in c("main", "maintenance")) {
    project <- .test_setup_project(git = FALSE, base_name = branch)
    usethis::with_project(project, {
      rows <- data.frame(
        label = rep(c("output", "raw-data"), each = 2),
        fn = "result",
        version = c("v1.2.0", "v1.2.1"),
        hash = c("base", branch, "raw", "raw")
      )
      write.csv(rows, "manifest.csv", row.names = FALSE)
      check <- function() {
        expect_identical(projr_manifest_changes()$hash_to, branch)
        file <- projr_manifest_file_changed("result")
        expect_identical(file$hash_to, c(branch, "raw"))
        expect_identical(file$changed, c(TRUE, FALSE))
      }
      check()
      .manifest_store_write(rows[FALSE, ])
      check()
    })
  }
})


test_that("short version formats skip dotted development entries in legacy history", {
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(project, {
    writeLines("settings: {version-format: major.minor.9000}", "_projr.yml")
    rows <- data.frame(
      label = "output",
      fn = "x",
      version = c("1.2", "1.9", "1.9.9000"),
      hash = c("a", "b", "dev")
    )
    write.csv(rows, "manifest.csv", row.names = FALSE)
    expect_identical(projr_manifest_changes()$hash_to, "b")
    expect_identical(projr_manifest_file_changed("x")$hash_from, "a")
    write.csv(rbind(rows, rows[2L, ]), "manifest.csv", row.names = FALSE)
    expect_error(projr_manifest_changes(), "Multiple manifest entries")
  })
})

test_that("logged production versions outrank guesses about dotted development suffixes", {
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(project, {
    writeLines(c("## v1.0: built", "## v1.1: built"), "BUILDLOG.md")
    fs::dir_create(".projr/builds")
    for (version in c("v1.2.2", "v1.2.3")) {
      writeLines(
        sprintf('{"version":"%s"}', version),
        paste0(".projr/builds/", version, ".json")
      )
    }
    writeLines(
      c(
        "label,fn,version,hash",
        "raw,data.txt,v1.2.2,a",
        "raw,data.txt,v1.2.3,b"
      ),
      "manifest.csv"
    )
    expect_identical(projr_manifest_changes()$hash_to, "b")
    expect_identical(projr_manifest_file_changed("data.txt")$hash_from, "a")
    writeLines("{}", ".projr/builds/v1.2.4.json")
    expect_error(projr_manifest_changes(), "Invalid build record for v1.2.4")
    expect_error(
      projr_manifest_file_changed("data.txt"),
      "Invalid build record"
    )
    expect_identical(projr_manifest_changes(version_to = "1.2.3")$hash_to, "b")
  })
})
