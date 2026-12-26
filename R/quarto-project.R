.quarto_root_file <- function() {
  paths <- .path_get(c("_quarto.yml", "_quarto.yaml"))
  if (!file.exists(paths[1L]) && file.exists(paths[2L])) {
    paths[2L]
  } else {
    paths[1L]
  }
}

# Quarto treats YAML 1.1 aliases such as Yes, No and On as labels.
.quarto_booleans <- list(
  "bool#yes" = function(x) if (tolower(x) == "true") TRUE else x,
  "bool#no" = function(x) if (tolower(x) == "false") FALSE else x
)

.quarto_project_present <- function() {
  file.exists(.quarto_root_file()) ||
    !is.null(.config_current(required = FALSE)$merged[["quarto-project"]])
}

.quarto_read <- function(path) {
  yaml::read_yaml(
    path,
    eval.expr = FALSE,
    readLines.warn = FALSE,
    handlers = c(.quarto_booleans, list(seq = identity))
  )
}

# Project options have already been normalized to a single CLI flag.
.quarto_output_override <- function(options) {
  at <- match("--output-dir", options$quarto_args)
  if (!is.na(at)) options$quarto_args[[at + 1L]]
}

# Quarto YAML uses / for the project root. Keep filesystem paths supplied
# by projr or returned in Quarto's inspected file lists unchanged.
.quarto_reference <- function(path) {
  if (!is.null(path)) sub("^/+", "", path)
}

.quarto_notebook_file <- function(entry) {
  .quarto_reference(if (is.list(entry)) entry$notebook else entry)
}

.quarto_filter_notebooks <- function(notebooks, excluded) {
  Filter(
    function(entry) {
      !.build_path_excluded(.quarto_notebook_file(entry), excluded)
    },
    notebooks
  )
}

# Resolve project settings without running Quarto or creating its cache.
.quarto_layers <- function(profile) {
  main <- .quarto_root_file()
  base <- if (file.exists(main)) .quarto_read(main)
  local <- .path_get(c("_quarto.yml.local", "_quarto.yaml.local"))
  local <- utils::head(local[file.exists(local)], 1L)
  config <- .config_current()
  settings <- config$merged[["quarto-project"]]
  if (length(config$quarto_output)) {
    settings$project[["output-dir"]] <- config$quarto_output
  }
  # Quarto reads root metadata before choosing profiles. Profile files
  # themselves do not supply further project metadata includes.
  root <- .quarto_merge(base, settings)
  includes <- c(
    root[["metadata-file"]],
    unlist(root[["metadata-files"]], use.names = FALSE)
  )
  layers <- list()
  if (length(includes)) {
    files <- .path_resolve_root(.quarto_reference(includes))
    files <- unique(files[file.exists(files)])
    layers <- stats::setNames(lapply(files, .quarto_read), files)
  }
  native <- .quarto_native(list(base = base, layers = layers))
  selection <- .quarto_merge(native, settings)$profile
  if (!length(profile)) {
    profile <- .env_profile_get_quarto()
  }
  if (!length(profile) && length(local)) {
    profile <- .quarto_read(local)$profile$default
  }
  if (!length(profile)) {
    profile <- selection$default
  }
  profiles <- unique(unlist(strsplit(
    unlist(profile, use.names = FALSE) %||% character(),
    "[ ,]+"
  )))
  # Quarto adds the implicit Connect profile before filling empty groups.
  if (
    !length(profiles) && identical(Sys.getenv("RSTUDIO_PRODUCT"), "CONNECT")
  ) {
    profiles <- "connect"
  }
  groups <- selection$group
  if (length(groups) && is.character(groups[[1L]])) {
    groups <- list(groups)
  }
  for (group in groups) {
    if (!any(profiles %in% unlist(group))) profiles <- c(profiles, group[[1L]])
  }
  paths <- character()
  for (name in rev(profiles[nzchar(profiles)])) {
    if (grepl("[/\\\\]|[[:cntrl:]]", name)) {
      stop(
        "Quarto profile names must be single filename components.",
        call. = FALSE
      )
    }
    files <- .path_get(paste0("_quarto-", name, c(".yml", ".yaml")))
    paths <- c(paths, utils::head(files[file.exists(files)], 1L))
  }
  paths <- unique(c(paths, local))
  layers <- c(layers, stats::setNames(lapply(paths, .quarto_read), paths))
  list(base = base, layers = layers, settings = settings, local = local)
}

.quarto_merge <- function(base, settings) {
  .yml_merge(base, settings, NULL, parents = "quarto-project")
}

# Quarto combines native arrays, including nested format resources.
# The projr overlay replaces sequences only after these layers are combined.
.quarto_native <- function(layers) {
  sequence <- function(x) is.list(x) && is.null(names(x))
  combine <- function(base, layer) {
    if (is.null(base)) {
      return(layer)
    }
    if (is.null(layer)) {
      return(base)
    }
    if (sequence(base) || sequence(layer)) {
      before <- if (sequence(base)) base else list(base)
      after <- if (sequence(layer)) layer else list(layer)
      return(unique(c(before, after)))
    }
    if (!is.list(base) || !is.list(layer)) {
      return(layer)
    }
    for (key in names(layer)) {
      base[[key]] <- combine(base[[key]], layer[[key]])
    }
    base
  }
  Reduce(combine, layers$layers, init = layers$base)
}

# Quarto treats a part title as a link only when it names an existing file.
# In particular, a navigation label in "text" is never a document path.
.quarto_chapter_link <- function(entry) {
  if (!is.list(entry)) {
    return(.quarto_reference(entry))
  }
  part <- .quarto_reference(entry[["part"]])
  if (.is_string(part) && fs::is_file(.path_resolve_root(part))) {
    return(part)
  }
  .quarto_reference(entry[["href"]] %||% entry[["file"]] %||% entry[["url"]])
}

.quarto_chapter_files <- function(chapters) {
  unlist(
    lapply(chapters, function(entry) {
      c(
        .quarto_chapter_link(entry),
        if (is.list(entry)) .quarto_chapter_files(entry$chapters)
      )
    }),
    use.names = FALSE
  )
}

# Keep parts around adjacent selections without moving a chapter back to its
# old position. A file-backed part needs its introduction selected first.
.quarto_chapters <- function(chapters, scripts, collapse = TRUE) {
  selected <- as.list(scripts)
  for (entry in Filter(is.list, chapters)) {
    introduction <- .quarto_chapter_link(entry)
    if (!length(entry$chapters)) {
      at <- which(.build_path_excluded(scripts, introduction))
      if (length(at)) {
        selected[[at]] <- entry
      }
      next
    }
    members <- c(introduction, .quarto_chapter_files(entry$chapters))
    positions <- which(.build_path_excluded(scripts, members))
    if (!length(positions)) {
      next
    }
    for (run in split(positions, cumsum(c(TRUE, diff(positions) != 1L)))) {
      files <- scripts[run]
      if (length(introduction)) {
        if (
          !.build_path_excluded(files[[1L]], introduction) ||
            length(files) == 1L
        ) {
          selected[run] <- .quarto_chapters(
            entry$chapters,
            files,
            collapse = FALSE
          )
          next
        }
        files <- files[-1L]
      }
      part <- entry
      part$chapters <- .quarto_chapters(entry$chapters, files)
      selected[run] <- list(NULL)
      selected[[run[[1L]]]] <- part
    }
  }
  if (collapse) Filter(Negate(is.null), selected) else selected
}

# Quarto expands globs even in a list of filenames. Anchor escaped names
# so a match in a nested directory cannot join the selected documents.
.quarto_literal_render <- function(files, type = "default") {
  special <- grepl("[*?{[]|^!|[+@!]\\(|\\([^)]*\\|", files)
  if (!any(special)) {
    return(files)
  }
  if (type %in% c("book", "manuscript")) {
    stop(
      "Quarto treats the selected ",
      type,
      " document as a glob. Rename ",
      files[which(special)[1L]],
      " before rendering.",
      call. = FALSE
    )
  }
  files[special] <- paste0(
    "./",
    gsub("([*?{}[(|)])", "[\\1]", files[special], perl = TRUE)
  )
  files
}

.quarto_retained_book_files <- function(book) {
  c(
    .quarto_chapter_link(book$references),
    .quarto_chapter_files(book$appendices)
  )
}

.quarto_selection <- function(config, scripts) {
  if (!length(scripts)) {
    return(NULL)
  }
  absolute <- fs::is_absolute_path(scripts)
  if (any(absolute)) {
    scripts[absolute] <- as.character(fs::path_rel(
      scripts[absolute],
      start = .path_get()
    ))
  }
  type <- config$project$type %||% "default"
  scripts <- .quarto_literal_render(scripts, type)
  switch(
    type,
    book = {
      retained <- .quarto_retained_book_files(config$book)
      chapters <- scripts[!.build_path_excluded(scripts, retained)]
      list(
        book = list(chapters = .quarto_chapters(config$book$chapters, chapters))
      )
    },
    manuscript = {
      matches <- .build_path_excluded(
        scripts,
        .quarto_reference(config$manuscript$article)
      )
      article <- if (any(matches)) scripts[matches][[1L]] else scripts[[1L]]
      notebooks <- lapply(setdiff(scripts, article), function(file) {
        for (entry in config$manuscript$notebooks) {
          if (
            is.list(entry) &&
              .build_path_excluded(file, .quarto_notebook_file(entry))
          ) {
            return(entry)
          }
        }
        file
      })
      list(manuscript = list(article = article, notebooks = notebooks))
    },
    list(project = list(render = as.list(scripts)))
  )
}

.build_quarto_project_config <- function(profile = NULL, scripts = NULL) {
  layers <- .quarto_layers(profile)
  config <- .quarto_merge(.quarto_native(layers), layers$settings)
  .quarto_merge(config, .quarto_selection(config, scripts))
}

# Quarto appends profile lists after reading the root. Remove just the
# overridden leaves so the active native files still supply all other values.
.quarto_without <- function(layer, settings) {
  for (key in intersect(names(layer), names(settings))) {
    if (!is.null(names(layer[[key]])) && !is.null(names(settings[[key]]))) {
      layer[[key]] <- .quarto_without(layer[[key]], settings[[key]])
    } else {
      layer[[key]] <- NULL
    }
  }
  layer
}

.quarto_override <- function(scripts, restore, profile, stage = FALSE) {
  layers <- .quarto_layers(profile)
  if (!stage && !length(scripts) && is.null(layers$settings)) {
    return()
  }
  config <- .quarto_merge(.quarto_native(layers), layers$settings)
  settings <- .quarto_merge(layers$settings, .quarto_selection(config, scripts))
  # Exclusion checks and rendering need the same output directory, even
  # when a native profile also specifies one.
  if (stage) {
    target <- .path_resolve_root(.dir_get_label_staged_path("docs"))
    if (!.path_can_relativise(target)) {
      stop(
        "Quarto requires a relative path for its output directory.",
        call. = FALSE
      )
    }
    settings$project[["output-dir"]] <- .path_force_rel(target)
  }
  for (path in names(layers$layers)) {
    layer <- layers$layers[[path]]
    # The local default selected the active profiles before this overlay.
    # Removing it here could make Quarto render a different profile.
    overrides <- settings
    if (path %in% layers$local) {
      overrides$profile <- NULL
    }
    remaining <- .quarto_without(layer, overrides)
    if (!identical(layer, remaining)) {
      restore(save = as.character(fs::path_real(path)))
      .quarto_write(remaining, path)
    }
  }
  path <- .quarto_root_file()
  # A pre-build hook may have created the file since the initial backup.
  if (file.exists(path) || fs::is_link(path)) {
    path <- fs::path_real(path)
  }
  restore(save = as.character(path))
  .quarto_write(.quarto_merge(layers$base, settings), path)
}

.quarto_write <- function(config, path) {
  yaml::write_yaml(
    config,
    .project_write_path(path),
    handlers = list(logical = .build_quarto_yaml_logical)
  )
}

# Inspection sees the authored output directory until the build stages it.
.quarto_inspect_matches_build <- function(profile) {
  is.null(.config_current()$quarto_output) &&
    is.null(.yml_get(NULL)[["quarto-project"]]) &&
    (!.build_docs_collect() ||
      is.null(.build_quarto_project_config(profile)$project[["output-dir"]]))
}

# Quarto subtracts excluded entries before walking any selected directories.
.quarto_render_files <- function(render, candidates, resources = FALSE) {
  root <- .path_get()
  if (any(grepl("[?*+@!][(]", render))) {
    stop(
      "Cannot check extended Quarto render patterns. Use explicit paths or simple globs.",
      call. = FALSE
    )
  }
  if (!resources && !any(grepl("[*?{[]|^!", render))) {
    paths <- .path_resolve_root(.quarto_reference(render))
    if (!any(dir.exists(paths))) {
      return(unique(as.character(paths[file.exists(paths)])))
    }
  }
  files <- as.character(fs::path_rel(candidates, start = root))
  dirs <- unique(dirname(files))
  while (length(setdiff(dirname(dirs), dirs))) {
    dirs <- union(dirs, dirname(dirs))
  }
  entries <- c(files, setdiff(dirs, "."))
  match_pattern <- function(pattern) {
    negative <- startsWith(pattern, "!")
    pattern <- sub("^!", "", pattern)
    anchored <- grepl("^([.]/|/)", pattern)
    pattern <- sub("^([.]/|/)", "", pattern)
    glob <- grepl("[*?{[]", pattern)
    if (!resources && !negative && !glob) {
      literal <- .path_resolve_root(pattern)
      if (!file.exists(literal)) {
        return(character())
      }
      return(as.character(fs::path_rel(literal, start = root)))
    }
    if (endsWith(pattern, "/") || dir.exists(.path_resolve_root(pattern))) {
      pattern <- paste0(sub("/$", "", pattern), "/**/*")
    }
    if (!anchored && !startsWith(pattern, "**/")) {
      pattern <- paste0("**/", pattern)
    }
    entries[grepl(.source_glob_regex(pattern, extended = TRUE), entries)]
  }
  matches <- lapply(render, match_pattern)
  negative <- startsWith(render, "!")
  selected <- setdiff(unlist(matches[!negative]), unlist(matches[negative]))
  # Resources are copied as matched files, without walking directories again.
  if (resources) {
    selected <- intersect(selected, files)
    if (!length(selected)) {
      return(character())
    }
    return(as.character(.path_resolve_root(selected)))
  }
  paths <- unlist(
    lapply(selected, function(entry) {
      if (entry == ".") {
        return(files)
      }
      if (entry %in% dirs) {
        return(files[startsWith(files, paste0(entry, "/"))])
      }
      entry
    }),
    use.names = FALSE
  )
  if (!length(paths)) {
    return(character())
  }
  as.character(.path_resolve_root(unique(paths)))
}

.quarto_extensions <- c("rmd", "rmarkdown", "ipynb", "qmd", "md", "markdown")

# Quarto walks matched directories after applying negatives. Limit broad
# patterns to documents so this walk cannot add excluded drafts back.
.quarto_late_render <- function(render) {
  render <- as.character(render %||% "**/*")
  positive <- !startsWith(render, "!")
  # A pre-render command may create a literal directory as well as its pages.
  paths <- .path_resolve_root(.quarto_reference(render))
  literal <- !grepl("[*?{[]", render)
  document <- tolower(tools::file_ext(render)) %in% .quarto_extensions
  dirs <- positive &
    literal &
    (dir.exists(paths) | (!document & !file.exists(paths)))
  if (any(dirs)) {
    relative <- sub("^([.]/|/)", "", sub("/$", "", render[dirs]))
    render[dirs] <- paste0("./", relative, "/*")
  }
  trailing <- positive & endsWith(render, "/")
  if (any(trailing)) {
    render[trailing] <- paste0(render[trailing], "*")
  }
  broad <- positive & basename(render) %in% c("*", "**")
  ambiguous <- positive &
    !broad &
    grepl("[*?{[]", render) &
    !grepl("[.]([a-zA-Z]+|[{][a-zA-Z,]+[}])$", render)
  if (any(ambiguous)) {
    stop(
      "Cannot safely exclude pages after Quarto pre-render with pattern ",
      render[which(ambiguous)[1L]],
      ". Use document extensions or **/*.",
      call. = FALSE
    )
  }
  if (any(broad)) {
    extensions <- gsub(
      "([a-z])",
      "[\\1\\U\\1\\E]",
      .quarto_extensions,
      perl = TRUE
    )
    documents <- paste0("**/*.{", paste(extensions, collapse = ","), "}")
    render[broad] <- paste0(
      sub("([*][*]/)?[*]+$", "", render[broad]),
      documents
    )
  }
  render
}

# Quarto adds navigation pages and a custom 404 page to a book's render list.
.quarto_book_inputs <- function(config) {
  book <- config$book
  files <- c(
    .quarto_chapter_files(book$chapters),
    .quarto_retained_book_files(book)
  )
  footer <- book[["page-footer"]] %||% config$website[["page-footer"]]
  if (is.list(footer)) {
    for (region in footer[c("left", "right", "center")]) {
      for (item in region) {
        if (
          is.list(item) &&
            .is_string(item$href) &&
            !grepl("^[[:alpha:]]+:", item$href)
        ) {
          files <- c(files, .quarto_reference(item$href))
        }
      }
    }
  }
  extensions <- .quarto_extensions
  files <- files[tolower(tools::file_ext(files)) %in% extensions]
  fallback <- paste0("404.", extensions)
  fallback <- utils::head(fallback[file.exists(.path_get(fallback))], 1L)
  files <- c(files, fallback)
  if (!length(files)) {
    return(character())
  }
  unique(as.character(.path_resolve_root(files)))
}

# Quarto may copy a linked file by either the literal or decoded name.
# Strip URL suffixes first so escaped question marks and hashes stay in names.
.quarto_asset_paths <- function(links) {
  links <- sub("[?#].*$", "", links)
  encoded <- links[grepl("%[[:xdigit:]]{2}", links) & !grepl("%00", links)]
  if (length(encoded)) {
    decoded <- curl::curl_unescape(encoded)
    links <- unique(c(links, decoded[validUTF8(decoded)]))
  }
  .quarto_reference(links[!grepl("^[[:alpha:]]+:|^//|[\r\n]", links)])
}

# Quarto inspection omits website assets and can be unavailable until a
# script generates a chapter. Read resource fields, never navigation labels.
.quarto_local_assets <- function(config) {
  keys <- c(
    "css",
    "theme",
    "logo",
    "logo-href",
    "favicon",
    "image",
    "cover-image",
    "background-image",
    "title-block-banner",
    "bibliography",
    "csl",
    "template",
    "template-partials",
    "filters"
  )
  navigation_keys <- c(
    "navbar",
    "sidebar",
    "page-footer",
    "other-links",
    "code-links"
  )
  collect <- function(node, resource = FALSE, navigation = "") {
    if (is.character(node) && resource) {
      return(node)
    }
    if (!is.list(node)) {
      return(NULL)
    }
    # An existing section file takes precedence over the item's href.
    section <- node[["section"]]
    if (navigation == "sidebar" && .is_string(section)) {
      path <- .path_resolve_root(.quarto_reference(section))
      if (file.exists(path) && !dir.exists(path)) {
        node$href <- section
        node$file <- node$url <- NULL
      }
    }
    fields <- names(node)
    unlist(
      lapply(seq_along(node), function(i) {
        key <- fields[i] %||% ""
        link <- nzchar(navigation) && key %in% c("", "href", "file", "url")
        child <- resource && key %in% c("", "light", "dark", "file", "path")
        collect(
          node[[i]],
          key %in% keys || link || child,
          if (key %in% navigation_keys) key else navigation
        )
      }),
      use.names = FALSE
    )
  }
  # Quarto splits commands on spaces outside double quotes. Wrappers and
  # interpreter options can put the script anywhere among the arguments.
  commands <- unlist(
    config$project[c("pre-render", "post-render")],
    use.names = FALSE
  )
  scripts <- unlist(
    lapply(commands, function(command) {
      scan(
        text = command,
        what = "",
        quote = '"',
        quiet = TRUE,
        na.strings = NULL
      )
    }),
    use.names = FALSE
  )
  scripts <- sub("^--[^=]+=", "", scripts)
  links <- .quarto_asset_paths(collect(config))
  assets <- unique(c(links, scripts))
  assets <- assets[!grepl("^[[:alpha:]]+:|^//|[\r\n]", assets)]
  if (!length(assets)) {
    return(character())
  }
  paths <- .path_resolve_root(assets)
  paths[fs::is_file(paths)]
}

# Only image and font paths are files. Names, labels and other inline
# settings must never be opened as YAML.
.quarto_brand_assets <- function(data, directory) {
  if (!is.list(data)) {
    return(character())
  }
  path <- function(x) {
    if (is.character(x)) {
      return(x)
    }
    if (is.list(x)) {
      unlist(lapply(x[c("light", "dark", "path")], path), use.names = FALSE)
    }
  }
  logo <- data$logo
  if (is.list(logo)) {
    images <- lapply(logo$images, path)
    sizes <- unlist(
      lapply(logo[c("small", "medium", "large")], path),
      use.names = FALSE
    )
    logo <- c(setdiff(sizes, names(images)), unlist(images))
  }
  fonts <- if (is.list(data$typography)) {
    lapply(data$typography$fonts, function(font) {
      if (is.list(font) && identical(font$source, "file")) {
        lapply(font$files, path)
      }
    })
  }
  refs <- .quarto_asset_paths(c(logo, unlist(fonts)))
  if (!length(refs)) {
    return(character())
  }
  assets <- fs::path_abs(refs, start = directory)
  assets[fs::is_file(assets)]
}

# A project-level brand can be overridden at the root or disabled entirely.
# Inline settings still allow Quarto's last nonempty default file to apply.
.quarto_brand_files <- function(config) {
  brand <- config$brand %||% config$project$brand
  if (identical(brand, FALSE)) {
    return(character())
  }
  result <- character()
  modes <- intersect(names(brand), c("light", "dark"))
  implicit <- !is.character(brand) && !length(modes)
  files <- if (implicit) {
    if (is.list(brand)) {
      result <- .quarto_brand_assets(brand, .path_get())
    }
    defaults <- c("_brand.yml", "_brand.yaml")
    rev(c(defaults, file.path("_brand", defaults)))
  } else if (length(modes)) {
    unlist(Filter(is.character, brand[modes]), use.names = FALSE)
  } else {
    brand
  }
  if (!length(files)) {
    return(result)
  }
  files <- .path_resolve_root(.quarto_reference(files))
  for (file in files[fs::is_file(files)]) {
    data <- .quarto_read(file)
    if (implicit && !length(data)) {
      next
    }
    result <- c(result, file, .quarto_brand_assets(data, dirname(file)))
    if (implicit) break
  }
  unique(result)
}

# A project language file also loads its sibling translations, e.g.
# labels-fr.yaml. Quarto additionally reads the default _language.yml family.
.quarto_language_files <- function(language) {
  files <- c(
    "_language.yml",
    if (.is_string(language)) .quarto_reference(language)
  )
  unlist(
    lapply(unique(files), function(file) {
      path <- .path_resolve_root(file)
      name <- basename(path)
      stem <- tools::file_path_sans_ext(name)
      ext <- substring(name, nchar(stem) + 1L)
      siblings <- list.files(dirname(path), all.files = TRUE)
      matches <- siblings == name |
        (startsWith(siblings, paste0(stem, "-")) & endsWith(siblings, ext))
      paths <- file.path(dirname(path), siblings[matches])
      paths[fs::is_file(paths)]
    }),
    use.names = FALSE
  )
}

# Pass a verified local HTML file directly to the parser. For inline
# markup supply bytes so that text cannot be opened as a path or URL.
.quarto_html_links <- function(input) {
  page <- xml2::read_html(
    input,
    encoding = "UTF-8",
    options = c("NONET", "RECOVER", "NOERROR", "NOWARNING")
  )
  # Empty files and comments can produce a document without a root node.
  if (!inherits(page, "xml_node")) {
    return(character())
  }
  xml2::xml_text(xml2::xml_find_all(page, "//@href | //@src | //@poster"))
}

.quarto_markup_links <- function(text) {
  text <- unique(text[grepl("[<[]", text)])
  unlist(
    lapply(text, function(value) {
      html <- commonmark::markdown_html(value)
      .quarto_html_links(charToRaw(enc2utf8(paste0("<body>", html, "</body>"))))
    }),
    use.names = FALSE
  )
}

# Only read the fragment. Its destinations are inputs, not more fragments.
.quarto_fragment_links <- function(path) {
  if (endsWith(path, ".html")) {
    return(.quarto_html_links(as.character(path)))
  }
  # Quarto expands other fragments as a single UTF-8 Markdown document.
  con <- file(path, open = "rb", raw = TRUE)
  on.exit(close(con))
  lines <- readLines(con, warn = FALSE, skipNul = TRUE)
  lines <- iconv(lines, from = "UTF-8", to = "UTF-8", sub = "\uFFFD")
  .quarto_markup_links(paste(lines, collapse = "\n"))
}

# Smart includes accept a filename, {file: ...}, {text: ...} or a list
# mixing them. Pandoc's shorter include variables always contain markup.
.quarto_includes <- function(config) {
  files <- text <- character()
  visit <- function(node, mode = "") {
    if (is.character(node)) {
      if (mode == "file") {
        files <<- c(files, node)
      }
      if (mode == "text") text <<- c(text, node)
    } else if (is.list(node)) {
      for (i in seq_along(node)) {
        key <- names(node)[i] %||% ""
        child <- if (
          key %in%
            c("include-in-header", "include-before-body", "include-after-body")
        ) {
          "file"
        } else if (
          key %in% c("header-includes", "include-before", "include-after")
        ) {
          "text"
        } else if (mode == "file" && key %in% c("file", "text")) {
          key
        } else if (!nzchar(key)) {
          mode
        } else {
          ""
        }
        visit(node[[i]], child)
      }
    }
  }
  visit(config)
  list(files = files[!is.na(files)], text = text[!is.na(text)])
}

# Quarto expands header and footer filenames from each selected page's
# directory. Other site text can link to files without itself being a path.
.quarto_page_assets <- function(config, documents) {
  # Inspection can simplify arrays of mappings to data frames, where
  # selecting even one missing column by name would fail.
  fields <- function(node, keys) node[names(node) %in% keys]
  margins <- c("margin-header", "margin-footer")
  sites <- fields(config, c("website", "site", "book"))
  fragments <- lapply(sites, function(site) {
    if (!is.list(site)) {
      return(NULL)
    }
    sidebars <- site[["sidebar"]]
    if (!is.null(names(sidebars))) {
      sidebars <- list(sidebars)
    }
    c(
      fields(site, c("body-header", "body-footer", margins)),
      lapply(sidebars, fields, keys = c("header", "footer"))
    )
  })
  formats <- config[["format"]]
  fragments <- c(
    fragments,
    fields(config, margins),
    lapply(formats, fields, keys = margins)
  )
  includes <- .quarto_includes(config)
  text <- unlist(c(sites, fragments, includes$text), use.names = FALSE)
  fragments <- as.character(unlist(
    c(fragments, includes$files),
    use.names = FALSE
  ))
  root <- .path_get()
  dirs <- unique(c(root, dirname(fs::path_abs(documents, start = root))))
  resolve <- function(refs, literal = FALSE) {
    if (!length(refs)) {
      return(character())
    }
    rooted <- startsWith(refs, "/")
    # Fragment filenames are literal, including '#' and '?'. Quarto can
    # also use absolute paths or inputs in a sibling output directory.
    if (literal) {
      paths <- fs::path_abs(.quarto_reference(refs[rooted]), start = root)
      candidates <- refs
    } else {
      paths <- fs::path_abs(.quarto_asset_paths(refs[rooted]), start = root)
      candidates <- .quarto_asset_paths(refs[!rooted])
    }
    for (dir in dirs) {
      paths <- c(paths, fs::path_abs(candidates, start = dir))
    }
    paths <- unique(paths[file.exists(paths)])
    paths[fs::is_file(paths)]
  }
  fragments <- fragments[
    !is.na(fragments) &
      !grepl("^[[:alpha:]][[:alnum:]+.-]+:|^//|[\r\n<>]", fragments)
  ]
  files <- resolve(fragments, literal = TRUE)
  links <- c(
    .quarto_markup_links(text),
    unlist(lapply(files, .quarto_fragment_links), use.names = FALSE)
  )
  unique(c(files, resolve(c(fragments, links))))
}

.quarto_config_files <- function(profile, documents = character()) {
  main <- .quarto_root_file()
  layers <- .quarto_layers(profile)
  config <- .quarto_merge(.quarto_native(layers), layers$settings)
  paths <- c(
    main[file.exists(main)],
    names(layers$layers),
    .quarto_language_files(config[["language"]]),
    .quarto_local_assets(config),
    .quarto_page_assets(config, documents),
    .quarto_brand_files(config)
  )
  resources <- config$project$resources
  if (identical(config$project$type, "manuscript")) {
    resources <- c(resources, config$manuscript$resources)
  }
  resources <- unlist(resources, use.names = FALSE)
  if (!length(resources)) {
    return(paths)
  }

  # Unlike render entries, even a literal resource can match at any depth.
  top <- fs::dir_ls(.path_get(), all = TRUE)
  top <- top[!basename(top) %in% c(".git", ".quarto", ".projr", "renv")]
  dirs <- fs::is_dir(top) & !fs::is_link(top)
  files <- c(
    top[!dirs],
    fs::dir_ls(
      top[dirs],
      all = TRUE,
      recurse = TRUE,
      type = c("file", "symlink")
    )
  )
  c(paths, .quarto_render_files(resources, files, resources = TRUE))
}

# When a chapter is still missing, mirror Quarto's projectConfigResources
# on effective metadata. Navigation and scripts have separate rules above.
.quarto_metadata_resources <- function(config) {
  type <- config$project$type %||% "default"
  ignore <- c(
    "project",
    if (type %in% c("book", "website")) c("website", "site"),
    if (type == "book") "book"
  )
  collect <- function(node, parent = "") {
    if (is.character(node)) {
      return(node)
    }
    if (!is.list(node)) {
      return(NULL)
    }
    unlist(
      lapply(seq_along(node), function(i) {
        key <- names(node)[i] %||% ""
        if (
          key %in% ignore || (parent == "html-math-method" && key == "method")
        ) {
          return(NULL)
        }
        collect(node[[i]], key)
      }),
      use.names = FALSE
    )
  }
  # Language file paths are project-relative, even with a leading slash.
  if (.is_string(config[["language"]])) {
    config$language <- NULL
  }
  refs <- unique(collect(config))
  if (!length(refs)) {
    return(character())
  }
  # Arbitrary metadata (for example prose) may exceed filename limits.
  paths <- fs::path_abs(refs, start = .path_get())
  paths <- paths[file.exists(paths)]
  paths[fs::is_file(paths)]
}

.build_document_inputs <- function(engines, profile, inspect_quarto) {
  documents <- .build_document_sources(engines, profile, inspect_quarto)
  if (!"quarto_project" %in% names(engines)) {
    return(list(paths = documents))
  }
  pending <- match("quarto_project", names(engines)) > 1L &&
    !all(file.exists(documents))
  paths <- c(documents, .quarto_config_files(profile, documents))
  if (pending) {
    config <- .build_quarto_project_config(profile, engines[["quarto_project"]])
    if (identical(config$project$type, "manuscript")) {
      config$manuscript$notebooks <- .quarto_filter_notebooks(
        config$manuscript$notebooks,
        .project_excluded_documents(engines)
      )
    }
    paths <- c(paths, .quarto_metadata_resources(config))
  }
  list(paths = unique(paths), pending = pending)
}

.quarto_inspected_files <- function(files) {
  unique(c(files$input, files$config, files$resources, files$configResources))
}

# Hooks and Quarto itself can add inputs after the read-only preview.
.quarto_check_before_clear <- function(engines, profile) {
  if (!"quarto_project" %in% names(engines)) {
    return(invisible(NULL))
  }
  inputs <- .build_document_inputs(engines, profile, inspect_quarto = FALSE)
  .dir_check_overlaps(scripts = inputs$paths)
  .files_check_stage_outputs(inputs$paths)
  if (inputs$pending) {
    return(invisible(NULL))
  }
  restore <- .build_engines_backup_project(engines)
  on.exit(restore())
  selected <- .build_engines_override_project(engines, restore, profile)
  if ("quarto_project" %in% names(selected)) {
    actual <- .build_quarto_project_inspect(profile)
    inputs <- c(
      .quarto_inspected_files(actual$files),
      .quarto_page_assets(actual$config, actual$files$input)
    )
    .dir_check_overlaps(scripts = inputs)
    .files_check_stage_outputs(inputs)
  }
  invisible(NULL)
}

# Parse project flags once, before the wrapper and CLI paths diverge.
.quarto_project_args <- function(args) {
  # Both positional and partially matched arguments can bind wrapper input.
  invalid_target <- function() {
    stop(
      "Quarto project input must be the project root. Select documents with steps.",
      call. = FALSE
    )
  }
  keys <- names(args) %||% rep("", length(args))
  target <- which(startsWith("input", keys))
  if (length(target)) {
    input <- args[[target[1L]]]
    if (
      length(target) > 1L ||
        (!is.null(input) &&
          (!.is_string(input) || !.build_path_excluded(input, ".")))
    ) {
      invalid_target()
    }
    args <- args[-target]
  }
  # The CLI fallback converts underscores in named options to hyphens.
  # Check equivalent spellings together before validating forwarded flags.
  for (key in c("output_dir", "quarto_args", "pandoc_args", "profile")) {
    alias <- chartr("_", "-", key)
    at <- which(names(args) %in% c(key, alias))
    if (length(at) > 1L) {
      stop(
        "Specify --",
        alias,
        " only once for a Quarto project.",
        call. = FALSE
      )
    }
    if (length(at)) names(args)[at] <- key
  }
  if (any(grepl("^(output[-_]dir|profile)=", names(args)))) {
    stop(
      "Supply output_dir and profile as named values.",
      call. = FALSE
    )
  }
  output <- args[["output_dir"]]
  args$output_dir <- NULL
  if (!is.null(output) && (!.is_string(output) || startsWith(output, "-"))) {
    stop("Missing value for --output-dir.", call. = FALSE)
  }
  for (key in c("quarto_args", "pandoc_args")) {
    flags <- args[[key]]
    for (option in c("--profile", "--output-dir")) {
      at <- which(
        flags == option | startsWith(as.character(flags), paste0(option, "="))
      )
      if (!length(at)) {
        next
      }
      if (
        length(at) > 1L ||
          (option == "--profile" && length(args$profile)) ||
          (option == "--output-dir" && length(output))
      ) {
        stop(
          "Specify ",
          option,
          " only once for a Quarto project.",
          call. = FALSE
        )
      }
      if (flags[[at]] == option) {
        value <- flags[at + 1L]
        flags <- flags[-c(at, at + 1L)]
      } else {
        value <- substring(flags[[at]], nchar(option) + 2L)
        flags <- flags[-at]
      }
      if (!.is_string(value) || startsWith(value, "-")) {
        stop("Missing value for ", option, ".", call. = FALSE)
      }
      if (option == "--profile") {
        args$profile <- value
      } else {
        output <- value
      }
    }
    # Leading bare CLI arguments are also render targets.
    if (length(flags) && !startsWith(flags[[1L]], "-")) {
      invalid_target()
    }
    if (length(args[[key]])) args[[key]] <- if (length(flags)) flags
  }
  if (length(output)) {
    if (.build_docs_collect()) {
      stop(
        "Cannot use --output-dir while projr collects Quarto documents.",
        call. = FALSE
      )
    }
    args$quarto_args <- c(args$quarto_args, "--output-dir", output)
  }
  args
}
