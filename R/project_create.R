#' Create a new Framework project (internal)
#'
#' Low-level function that creates a complete Framework project. This is called
#' by user-facing functions like [new()] and [new_project()].
#' Users should typically use [new()] instead.
#'
#' @param name Project name (used for project title)
#' @param location Full path to the project directory (will be created)
#' @param type Project type: "project", "project_sensitive", "course", "presentation"
#' @param author List with name, email, affiliation
#' @param packages List with use_renv (logical) and default_packages (list of package configs)
#' @param directories Named list of directory paths (notebooks, scripts, functions, etc.)
#' @param extra_directories List of additional custom directories
#' @param ai List with enabled, assistants, canonical_content
#' @param git List with use_git, hooks, gitignore_content. With use_git, a
#'   project inside an existing git work tree is left to that repository:
#'   no git init and no initial commit.
#' @param scaffold List with seed_on_scaffold, seed, set_theme_on_scaffold, ggplot_theme, ide, positron
#' @param quarto List with html and revealjs format configurations for Quarto
#' @param render_dirs Named list of render directory paths for Quarto outputs
#'
#' @return List with success status, project path, and project ID
#' @keywords internal
#' @export
project_create <- function(
  name,
  location,
  type = "project",
  author = list(name = "", email = "", affiliation = ""),
  packages = list(use_renv = FALSE, default_packages = list()),
  directories = list(),
  extra_directories = list(),
  ai = list(enabled = FALSE, assistants = c(), canonical_content = ""),
  git = list(use_git = TRUE, hooks = list(), gitignore_content = ""),
  scaffold = list(
    seed_on_scaffold = FALSE,
    seed = "",
    set_theme_on_scaffold = TRUE,
    ggplot_theme = "theme_minimal"
  ),
  connections = NULL,
  env = NULL,
  quarto = NULL,
  render_dirs = NULL
) {
  # A resolved spec (from spec_resolve()) as the first argument
  if (is.list(name) && !is.null(name$spec_version)) {
    checkmate::assert_string(location, min.chars = 1)
    return(invisible(.project_create_from_spec(name, location)))
  }

  # Validate inputs
  checkmate::assert_string(name, min.chars = 1)
  checkmate::assert_string(location, min.chars = 1)
  checkmate::assert_choice(type, c("project", "project_sensitive", "course", "presentation", "bare"))
  checkmate::assert_list(author)
  checkmate::assert_list(packages)
  checkmate::assert_list(directories)
  checkmate::assert_list(ai)
  checkmate::assert_list(git)
  checkmate::assert_list(scaffold)
  if (!is.null(connections)) {
    checkmate::assert_list(connections)
  }
  if (!is.null(env)) {
    checkmate::assert(
      checkmate::check_character(env, len = 1),
      checkmate::check_list(env)
    )
  }

  # "bare" projects get settings.yml, an .Rproj, and (optionally) git -- nothing else
  is_bare <- identical(type, "bare")

  # Backfill render directory defaults when not provided
  if (is.null(render_dirs) || length(render_dirs) == 0) {
    render_dirs <- .default_render_dirs_for_type(type)
  }

  # Ensure quarto list exists and has a root render_dir if catalog defines one
  if (is.null(quarto)) {
    quarto <- list()
  }
  if (is.null(quarto$render_dir)) {
    default_root_dir <- .default_root_render_dir_for_type(type)
    if (!is.null(default_root_dir)) {
      quarto$render_dir <- default_root_dir
    }
  }

  # Use location as the full project directory path
  project_dir <- path.expand(location)

  # Check if directory already exists
  if (dir.exists(project_dir)) {
    stop("Project directory already exists: ", project_dir)
  }

  # Create project directory
  dir.create(project_dir, recursive = TRUE)
  message("Created project directory: ", project_dir)

  # Create subdirectories from directories config
  .create_project_directories(project_dir, directories, extra_directories, render_dirs)

  # For project/project_sensitive: use split files in settings/
  # For course/presentation: everything inline in settings.yml
  use_split_files <- type %in% c("project", "project_sensitive")

  settings_dir <- file.path(project_dir, "settings")
  if (use_split_files) {
    dir.create(settings_dir, recursive = TRUE, showWarnings = FALSE)
  }

  # Connections: split file for project/project_sensitive, inline for course/presentation
  connections_rel_path <- if (use_split_files) "settings/connections.yml" else NULL

  .create_project_config(
    project_dir = project_dir,
    name = name,
    type = type,
    author = author,
    packages = packages,
    directories = directories,
    extra_directories = extra_directories,
    ai = ai,
    git = git,
    scaffold = scaffold,
    settings_dir = settings_dir,
    connections = connections,
    connections_file = connections_rel_path,
    render_dirs = render_dirs,
    quarto = quarto
  )

  # Only create separate connections file for split-file projects
  if (use_split_files) {
    .create_connections_file(
      project_dir = project_dir,
      connections = connections,
      relative_path = connections_rel_path
    )
  }

  if (!is_bare) {
    .create_env_file(
      project_dir = project_dir,
      env_config = env
    )
  }

  # Create .gitignore: the given content, else the template for the project
  # type. Every project gets one, because .env holds secrets.
  gitignore <- git$gitignore_content %||% ""
  if (!nzchar(paste(gitignore, collapse = ""))) {
    gitignore <- .spec_gitignore(type, identical(type, "project_sensitive"), list())
  }
  .create_gitignore(project_dir, gitignore)

  # Create AI context files
  if (ai$enabled && !is_bare) {
    .create_ai_files(project_dir, ai$assistants, ai$canonical_content, type, name)
  }

  # Create scaffold.R with seed and theme setup
  if (!is_bare) {
    .create_scaffold_file(project_dir, scaffold)
  }

  # Editor files follow scaffold.ide
  editors <- .ide_files(scaffold$ide, positron = scaffold$positron)
  if (editors$rproj) {
    .create_rproj_file(project_dir, name)
  }
  if (!is_bare && editors$workspace) {
    .create_code_workspace(project_dir, name)
  }

  # Create stub files for specific project types
  .create_stub_files(project_dir, type, name, author)

  # Initialize renv if requested (before git so renv files are committed)
  if (packages$use_renv) {
    .init_renv(project_dir)
  }

  # Generate Quarto configuration files (before git so configs are committed)
  if (!is_bare && (!is.null(quarto) || !is.null(render_dirs))) {
    root_output_dir <- NULL
    if (!is.null(quarto) && !is.null(quarto$render_dir)) {
      root_output_dir <- quarto$render_dir
    }
    quarto_result <- quarto_generate_all(
      project_path = project_dir,
      project_type = type,
      render_dirs = render_dirs,
      quarto_settings = quarto,
      directories = directories,
      root_output_dir = root_output_dir
    )
    if (quarto_result$success) {
      message("[ok] Generated ", quarto_result$count, " Quarto configuration file(s)")
    }
  }

  # Initialize git repository LAST so all files are included in initial commit
  if (git$initialize %||% git$use_git %||% TRUE) {
    .init_git_repo(project_dir, git$hooks)
  }

  # Add to project registry (skip for temp directories used in tests)
  project_id <- NULL
  if (!.fw_temp_path(project_dir)) {
    project_id <- add_project_to_config(project_dir)
  }

  message("[ok] Project created successfully: ", project_dir)

  list(
    success = TRUE,
    path = project_dir,
    id = project_id
  )
}

# normalizePath() for a path that may not exist yet: the deepest folder
# that exists is normalized and the rest appended. normalizePath() alone
# leaves a missing path as given, so on Windows C:/Users/RUNNER~1/... (a
# short name, as tempdir() can be) wouldn't match C:/Users/runneradmin/....
#' @keywords internal
.fw_normalize_path <- function(path) {
  path <- path.expand(path)
  rest <- character()
  while (!file.exists(path) && !identical(dirname(path), path)) {
    rest <- c(basename(path), rest)
    path <- dirname(path)
  }
  path <- normalizePath(path, winslash = "/", mustWork = FALSE)
  if (length(rest) > 0) path <- paste(c(sub("/+$", "", path), rest), collapse = "/")
  path
}

# Projects in temporary folders (tests, scratch runs) are left out of the
# registry, so project_list() doesn't fill with folders that vanish
#' @keywords internal
.fw_temp_path <- function(path) {
  path <- .fw_normalize_path(path)
  temp <- unique(c(
    .fw_normalize_path(tempdir()),
    .fw_normalize_path(dirname(tempdir()))
  ))
  # The macOS temporary folders, matched as strings so the check is the same
  # on every platform (normalizePath() adds a drive letter on Windows)
  grepl("^(/private)?(/tmp|/var/folders)/", sub("^[A-Za-z]:(?=/)", "", path, perl = TRUE)) ||
    any(startsWith(tolower(path), tolower(paste0(temp, "/"))))
}

# Directory entries that name a file (presentation: presentation.qmd), which
# project creation and bootstrap() must not make into folders
#' @keywords internal
.fw_is_file_entry <- function(path) {
  grepl("\\.(qmd|Rmd|R|md)$", path)
}

#' Create project subdirectories
#' @keywords internal
.create_project_directories <- function(project_dir, directories, extra_directories, render_dirs = NULL) {

  # Create standard directories
  for (dir_name in directories) {
    if (!is.null(dir_name) && nzchar(dir_name)) {
      # Skip output directories to avoid clutter; they'll be created on demand by renders
      if (grepl("^outputs/", dir_name)) {
        next
      }
      # Skip if this looks like a file (has a file extension)
      if (.fw_is_file_entry(dir_name)) {
        next
      }

      dir_path <- file.path(project_dir, dir_name)
      dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
      message("  Created: ", dir_name)
    }
  }

  # Create extra directories
  if (length(extra_directories) > 0) {
    for (extra_dir in extra_directories) {
      if (!is.null(extra_dir$path) && nzchar(extra_dir$path)) {
        dir_path <- file.path(project_dir, extra_dir$path)
        dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
        message("  Created: ", extra_dir$path)
      }
    }
  }

  # Create render output directories (only for notebooks; others lazy-created on demand)
  if (!is.null(render_dirs) && length(render_dirs) > 0) {
    for (dir_name_idx in seq_along(render_dirs)) {
      dir_name <- render_dirs[[dir_name_idx]]
      dir_key <- names(render_dirs)[dir_name_idx]
      if (is.null(dir_name) || !nzchar(dir_name)) next

      # Only pre-create notebook render outputs to reduce clutter
      if (!is.null(dir_key) && !grepl("notebook", dir_key, ignore.case = TRUE)) next

      if (.fw_is_file_entry(dir_name)) next
      dir_path <- file.path(project_dir, dir_name)
      dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
      message("  Created render output: ", dir_name)
    }
  }
}

#' Convert data frame to list of lists for YAML serialization
#' JSON arrays of objects become data frames in R, but YAML needs list of lists
#' @keywords internal
.df_to_list_of_lists <- function(df) {

  if (is.null(df) || length(df) == 0) {
    return(list())
  }
  if (is.data.frame(df)) {
    return(lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE])))
  }
  # Already a list, return as-is
  if (is.list(df)) {
    return(df)
  }
  list()
}

#' Resolve default render directory mappings for a project type from the catalog
#' @keywords internal
.default_render_dirs_for_type <- function(type) {
  catalog_path <- system.file("settings/settings-catalog.yml", package = "framework")
  if (!file.exists(catalog_path)) {
    return(list())
  }
  catalog <- yaml::read_yaml(catalog_path)
  render_dirs <- catalog$project_types[[type]]$render_dirs
  if (is.null(render_dirs)) return(list())

  lapply(render_dirs, function(entry) {
    if (is.list(entry) && !is.null(entry$default)) {
      entry$default
    } else {
      entry
    }
  })
}

#' Resolve default root render_dir (if defined) for a project type
#' @keywords internal
.default_root_render_dir_for_type <- function(type) {
  catalog_path <- system.file("settings/settings-catalog.yml", package = "framework")
  if (!file.exists(catalog_path)) {
    return(NULL)
  }
  catalog <- yaml::read_yaml(catalog_path)
  rd <- catalog$project_types[[type]]$quarto$render_dir
  if (is.null(rd)) return(NULL)
  if (is.list(rd) && !is.null(rd$default)) {
    return(rd$default)
  }
  rd
}

#' Create project config.yml
#' @keywords internal
.create_project_config <- function(
  project_dir,
  name,
  type,
  author,
  packages,
  directories,
  extra_directories,
  ai,
  git,
  scaffold,
  settings_dir,
  connections = NULL,
  connections_file = NULL,
  render_dirs = NULL,
  quarto = NULL,
  security = NULL,
  data_hooks = NULL,
  tools = NULL,
  settings_layout = NULL,
  publish = NULL,
  data = NULL
) {
  # Split settings files for project and project_sensitive by default, a
  # single settings.yml for the rest; a spec's settings_layout decides
  use_split_files <- identical(settings_layout %||% .spec_default_settings_layout(type), "split")
  if (!is.null(packages) && !is.null(tools$renv)) packages$use_renv <- isTRUE(tools$renv)

  # An app never calls scaffold() and renders nothing with Quarto, so its
  # settings keep only the workflow and editor choices
  app <- .fw_is_app(type)
  scaffold_settings <- list(
    seed_on_scaffold = scaffold$seed_on_scaffold %||% FALSE,
    seed = scaffold$seed %||% "",
    set_theme_on_scaffold = scaffold$set_theme_on_scaffold %||% TRUE,
    ggplot_theme = scaffold$ggplot_theme %||% "theme_minimal",
    notebook_format = .scaffold_notebook_format(scaffold) %||% "quarto",
    workflow = scaffold$workflow,
    positron = scaffold$positron %||% FALSE,
    source_all_functions = scaffold$source_all_functions %||% TRUE
  )
  if (app) {
    scaffold_settings <- scaffold_settings[c("notebook_format", "workflow", "positron")]
    quarto <- NULL
  }

  if (use_split_files) {
    # Ensure settings directory exists
    dir.create(settings_dir, recursive = TRUE, showWarnings = FALSE)

    # Main settings.yml with ONLY top-level metadata and directory structure
    # Everything else goes in split files
    main_config <- list(
      default = list(
        project_name = name,
        project_type = type,
        tools = if (length(tools) > 0) tools else NULL,

        # Directory configuration (inline for discoverability)
        directories = directories,
        extra_directories = if (length(extra_directories) > 0) extra_directories else NULL,
        render_dirs = render_dirs,

        # References to split files for ALL domain-specific settings
        author = "settings/author.yml",
        packages = "settings/packages.yml",
        git = "settings/git.yml",
        ai = "settings/ai.yml",
        scaffold = "settings/scaffold.yml",
        connections = connections_file,
        quarto = if (!app) "settings/quarto.yml",
        data = "settings/data.yml",
        security = security,
        data_hooks = if (length(data_hooks) > 0) data_hooks else NULL
      )
    )

    # Write main settings.yml
    if (!is.null(publish)) main_config$default$publish <- publish
    .fw_write_yaml(main_config, file.path(project_dir, "settings.yml"))
    message("  Created: settings.yml")

    # Write split files
    # Framework Cloud sends email = "" unless the person set a public email.
    # Leave the key out then, rather than write `email: ''`.
    author_out <- .author_normalize(author)
    if (!nzchar(author_out$email)) author_out$email <- NULL
    .fw_write_yaml(list(author = author_out), file.path(settings_dir, "author.yml"))

    .fw_write_yaml(list(packages = list(
      use_renv = packages$use_renv %||% FALSE,
      default_packages = .df_to_list_of_lists(packages$default_packages)
    )), file.path(settings_dir, "packages.yml"))

    .fw_write_yaml(list(git = list(
      enabled = git$initialize %||% git$use_git %||% TRUE,
      user_name = git$user_name %||% "",
      user_email = git$user_email %||% "",
      hooks = git$hooks
    )), file.path(settings_dir, "git.yml"))

    .fw_write_yaml(list(ai = list(
      enabled = ai$enabled %||% FALSE,
      canonical_file = ai$canonical_file %||% "AGENTS.md",
      assistants = ai$assistants
    )), file.path(settings_dir, "ai.yml"))

    .fw_write_yaml(list(scaffold = scaffold_settings), file.path(settings_dir, "scaffold.yml"))

    # Write quarto settings to split file
    if (!app) .fw_write_yaml(list(quarto = quarto %||% list()), file.path(settings_dir, "quarto.yml"))

    # The data catalog: the spec's entries nested by name, else empty
    .fw_write_yaml(list(data = .data_catalog_nest(data)), file.path(settings_dir, "data.yml"))

    message("  Created: settings/ directory with split configuration files")
  } else {
    # Single settings.yml file for presentation and course types
    config <- list(
      default = list(
        project_name = name,
        project_type = type,
        tools = if (length(tools) > 0) tools else NULL,

        # Author information
        author = .author_normalize(author),

        # Directories (inline for discoverability)
        directories = directories,
        extra_directories = if (length(extra_directories) > 0) extra_directories else NULL,
        render_dirs = render_dirs,
        quarto = quarto,

        # Package configuration
        packages = list(
          use_renv = packages$use_renv %||% FALSE,
          default_packages = .df_to_list_of_lists(packages$default_packages)
        ),

        # Git configuration
        git = list(
          enabled = git$initialize %||% git$use_git %||% TRUE,
          user_name = git$user_name %||% "",
          user_email = git$user_email %||% "",
          hooks = git$hooks
        ),

        # AI configuration
        ai = list(
          enabled = ai$enabled %||% FALSE,
          canonical_file = ai$canonical_file %||% "AGENTS.md",
          assistants = ai$assistants
        ),

        # Scaffold configuration
        scaffold = scaffold_settings,

        # Data catalog (inline for course/presentation)
        data = .data_catalog_nest(data),

        # Connections (inline for course/presentation), in the layout
        # db_connect() reads: default_database plus databases
        connections = .inline_connections(connections),

        security = security,
        data_hooks = if (length(data_hooks) > 0) data_hooks else NULL
      )
    )

    config_path <- file.path(project_dir, "settings.yml")
    # Nor does it use the framework database connection the defaults name
    if (app) config$default[c("quarto", "connections")] <- NULL
    if (!is.null(publish)) config$default$publish <- publish
    .fw_write_yaml(config, config_path)
    message("  Created: settings.yml")
  }
}

# Inline connections always use the current layout (default_database,
# databases, storage_buckets). The older options/connections shape nests
# under `connections:` as connections$connections, where db_connect() never
# looks, so convert it.
.inline_connections <- function(connections) {
  connections <- .spec_connections_from_settings(
    connections %||% .default_connections_configuration()
  )
  Filter(function(x) !is.null(x) && length(x) > 0, connections)
}

.default_connections_configuration <- function() {
  list(
    options = list(
      default_connection = "framework"
    ),
    connections = list(
      framework = list(
        driver = "sqlite",
        database = "framework.db"
      )
    )
  )
}

.create_connections_file <- function(project_dir, connections, relative_path) {
  config <- connections

  if (is.null(config) || length(config) == 0) {
    config <- .default_connections_configuration()
  } else if (any(c("databases", "storage_buckets", "default_database", "default_storage_bucket") %in% names(config))) {
    # The spec's shape: wrap it, so settings_read() finds it under `connections`
    config <- list(connections = config)
  } else {
    config$options <- config$options %||% list()
    config$connections <- config$connections %||% list()
    if (is.null(config$options$default_connection) && length(config$connections) > 0) {
      config$options$default_connection <- names(config$connections)[1]
    }
  }

  target_path <- file.path(project_dir, relative_path)
  dir.create(dirname(target_path), recursive = TRUE, showWarnings = FALSE)

  .fw_write_yaml(config, target_path)
  message("  Created: ", relative_path)
}

.create_env_file <- function(project_dir, env_config = NULL) {
  env_lines <- env_resolve_lines(env_config)
  env_path <- file.path(project_dir, ".env")
  writeLines(env_lines, env_path)
  message("  Created: .env")
}

# Make sure .gitignore ignores .env before the first commit. Git lets a later
# line override an earlier one, so the last line that mentions .env decides:
# when there is none, or it is a negation (!.env), `.env` is appended.
#' @keywords internal
.ensure_secrets_ignored <- function(project_dir) {
  path <- file.path(project_dir, ".gitignore")
  lines <- if (file.exists(path)) readLines(path, warn = FALSE) else character(0)
  env_lines <- grep("^!?/?(\\*\\*/)?(\\.env\\*?|\\*\\.env)$", trimws(lines), value = TRUE)
  last <- utils::tail(env_lines, 1)
  covered <- length(last) == 1 && !startsWith(last, "!")
  if (!covered) {
    writeLines(c(lines, "", "# Secrets (added by Framework)", ".env"), path)
    message("  Added .env to .gitignore")
  }
  invisible(!covered)
}

# Ask git itself whether .env is ignored. TRUE when there is no .env.
#' @keywords internal
.secrets_ignored_by_git <- function(project_dir) {
  if (!file.exists(file.path(project_dir, ".env"))) {
    return(TRUE)
  }
  status <- suppressWarnings(system2(
    "git", c("-c", "core.fsmonitor=false", "-C", shQuote(project_dir), "check-ignore", "-q", ".env"),
    stdout = FALSE, stderr = FALSE
  ))
  identical(as.integer(status), 0L)
}

# Add each folder publishing destination inside the project to .gitignore,
# as the security audit expects: rendered notebooks there can show private
# results. A public destination (meant to be committed, such as a GitHub
# Pages docs/) is left alone, except in a sensitive project. The lines go
# after the type's template and the .env rule.
#' @keywords internal
.ignore_publish_folders <- function(project_dir, publish, security = NULL) {
  folders <- .folder_destinations(list(publish = publish, security = security), project_dir)
  if (length(folders) == 0) return(invisible(character()))
  path <- file.path(project_dir, ".gitignore")
  lines <- if (file.exists(path)) readLines(path, warn = FALSE) else character()
  added <- unique(paste0("/", folders, "/"))
  added <- added[!added %in% trimws(lines)]
  if (length(added) == 0) return(invisible(character()))
  .ensure_secrets_ignored(project_dir)
  lines <- if (file.exists(path)) readLines(path, warn = FALSE) else character()
  writeLines(c(lines, "", "# Folder publishing destinations", added), path)
  invisible(added)
}

#' Create .gitignore file
#' @keywords internal
.create_gitignore <- function(project_dir, content) {
  gitignore_path <- file.path(project_dir, ".gitignore")
  writeLines(content, gitignore_path)
  message("  Created: .gitignore")
}

#' Create AI context files
#'
#' AGENTS.md is always the canonical context file, and Framework skills are
#' installed into .claude/skills/. If the user also selected Claude Code or
#' Copilot, those files are written as thin pointers to AGENTS.md rather than
#' duplicated copies.
#'
#' @keywords internal
.create_ai_files <- function(project_dir, assistants, canonical_content, type,
                             project_name = NULL) {
  if (length(assistants) == 0) {
    assistants <- list("agents")
  }

  # Fall back to directory name if no project name given
  if (is.null(project_name) || !nzchar(project_name)) {
    project_name <- basename(normalizePath(project_dir))
  }

  # Try to read config for dynamic generation
  config <- tryCatch(
    settings_read(file.path(project_dir, "settings.yml")),
    error = function(e) NULL
  )

  # Generate canonical AGENTS.md content. An admin-customized cloud blueprint
  # master wins outright; otherwise generate as usual.
  cloud_master <- .fw_cloud_agents_override(type, project_name)
  if (!is.null(cloud_master)) {
    content <- cloud_master
  } else if (!is.null(config)) {
    content <- ai_generate_context(
      project_path = project_dir,
      project_name = project_name,
      project_type = type,
      config = config
    )
  } else {
    content <- .load_ai_template(type, project_name)
  }

  # If still empty, use provided canonical_content
  if (is.null(content) || !nzchar(content)) {
    content <- canonical_content
  }

  writeLines(content, file.path(project_dir, "AGENTS.md"))
  message("  Created: AGENTS.md")

  # Install Framework skills (detailed instructions loaded on demand)
  .ai_install_skills(project_dir, type)

  # Pointer stubs for assistants that look for their own file
  if ("claude" %in% assistants) {
    writeLines(.ai_pointer_stub(project_name), file.path(project_dir, "CLAUDE.md"))
    message("  Created: CLAUDE.md (points to AGENTS.md)")
  }

  if ("copilot" %in% assistants) {
    dir.create(file.path(project_dir, ".github"), recursive = TRUE, showWarnings = FALSE)
    writeLines(.ai_pointer_stub(project_name),
               file.path(project_dir, ".github", "copilot-instructions.md"))
    message("  Created: .github/copilot-instructions.md (points to AGENTS.md)")
  }
}


#' Pointer stub content for non-canonical AI files
#' @keywords internal
.ai_pointer_stub <- function(project_name) {
  sprintf("# %s

Project instructions live in @AGENTS.md (the canonical AI context file) and in
the skills under `.claude/skills/`. Read AGENTS.md before working here; do not
duplicate its content in this file.
", project_name)
}

#' Load template content from inst/templates
#' @keywords internal
.load_template_content <- function(template_name) {
  template_path <- system.file(sprintf("templates/%s", template_name), package = "framework")
  if (file.exists(template_path)) {
    return(paste(readLines(template_path, warn = FALSE), collapse = "\n"))
  }
  NULL
}

#' Create scaffold.R file
#' @keywords internal
.create_scaffold_file <- function(project_dir, scaffold) {
  scaffold_content <- c(
    "# scaffold.R",
    "# This file is sourced by framework::scaffold() to set up your project environment",
    "",
    "# scaffold() already sets the random seed and the ggplot2 theme from",
    "# settings (scaffold: seed_on_scaffold, seed, set_theme_on_scaffold,",
    sprintf("# ggplot_theme). This project: seed %s, theme %s.",
            if (isTRUE(scaffold$seed_on_scaffold) && nzchar(scaffold$seed %||% "")) scaffold$seed else "off",
            if (isTRUE(scaffold$set_theme_on_scaffold) && nzchar(scaffold$ggplot_theme %||% "")) scaffold$ggplot_theme else "off"),
    "# Change them there rather than here, so they are not set twice.",
    "",
    "# Add your own setup below."
  )

  scaffold_path <- file.path(project_dir, "scaffold.R")
  writeLines(scaffold_content, scaffold_path)
  message("  Created: scaffold.R")
}

# A file name stem for a project name: lowercase ASCII letters, digits, and
# hyphens. A name with none of those (a name in another script) gets
# `fallback`, so files are never named ".Rproj" or ".code-workspace".
#' @keywords internal
.fw_file_stem <- function(name, fallback = "project") {
  stem <- gsub("[^a-z0-9-]", "", gsub("\\s+", "-", tolower(name)))
  if (grepl("[a-z0-9]", stem)) stem else fallback
}

#' Convert string to kebab-case
#' @keywords internal
.to_kebab_case <- function(str) {
  # Convert to lowercase
  result <- tolower(str)
  # Remove non-alphanumeric characters except spaces, underscores, and hyphens
  result <- gsub("[^a-z0-9 _-]", "", result)
  # Replace spaces and underscores with hyphens
  result <- gsub("[ _]+", "-", result)
  # Replace multiple hyphens with single hyphen
  result <- gsub("-+", "-", result)
  # Remove leading/trailing hyphens
  result <- gsub("^-|-$", "", result)
  # A name with no ASCII letters or digits still needs a file name
  if (!nzchar(result)) "project" else result
}

# Which editor files scaffold.ide asks for. Every choice but "none" gets an
# .Rproj: it is also how here::here() and RStudio find the project root when
# there is no .git, as in a Download ZIP. "vscode", "positron", and "both"
# add a .code-workspace. A missing value means an .Rproj and no workspace file.
#' @keywords internal
.ide_files <- function(ide, positron = FALSE) {
  ide <- tolower(ide %||% "rstudio")
  list(
    rproj = ide != "none",
    workspace = ide %in% c("vscode", "positron", "both") || isTRUE(positron)
  )
}

#' Create .Rproj file
#' @keywords internal
.create_rproj_file <- function(project_dir, name) {
  kebab_name <- .to_kebab_case(name)

  rproj_content <- c(
    "Version: 1.0",
    "",
    "RestoreWorkspace: No",
    "SaveWorkspace: No",
    "AlwaysSaveHistory: No",
    "",
    "EnableCodeIndexing: Yes",
    "UseSpacesForTab: Yes",
    "NumSpacesForTab: 2",
    "Encoding: UTF-8",
    "",
    "RnwWeave: knitr",
    "LaTeX: XeLaTeX"
  )

  rproj_path <- file.path(project_dir, sprintf("%s.Rproj", kebab_name))
  writeLines(rproj_content, rproj_path)
  message("  Created: ", sprintf("%s.Rproj", kebab_name))
}

#' Create .code-workspace file for VSCode/Positron
#' @param project_dir Project directory.
#' @param name Project name.
#' @param quarto Whether the project uses Quarto, which maps `.qmd` files.
#' @keywords internal
.create_code_workspace <- function(project_dir, name, quarto = TRUE) {
  kebab_name <- .to_kebab_case(name)
  # Quarto files only where the project uses Quarto
  associations <- if (isTRUE(quarto)) list(`*.qmd` = "quarto", `*.Rmd` = "rmarkdown")

  # Create basic workspace configuration
  workspace_config <- list(
    folders = list(
      list(path = ".")
    ),
    settings = list(
      `r.rterm.option` = c("--no-save", "--no-restore"),
      `r.sessionWatcher` = TRUE,
      `r.alwaysUseActiveTerminal` = TRUE,
      `files.associations` = associations
    )
  )

  workspace_config$settings <- Filter(Negate(is.null), workspace_config$settings)
  workspace_path <- file.path(project_dir, sprintf("%s.code-workspace", kebab_name))
  workspace_json <- jsonlite::toJSON(workspace_config, pretty = TRUE, auto_unbox = TRUE)
  writeLines(workspace_json, workspace_path)
  message("  Created: ", sprintf("%s.code-workspace", kebab_name))
}

#' Initialize git repository
#' @keywords internal
.init_git_repo <- function(project_dir, hooks) {
  # Check git is available
  if (!nzchar(Sys.which("git"))) {
    message("  Git not found - skipping repository initialization")
    message("  Install git and run 'git init' manually to enable version control")
    return(invisible(NULL))
  }

  # Inside an existing work tree (a folder of examples in another
  # repository), git init would make a nested repository that hides the
  # project from the one it sits in. Leave it to that repository.
  outer <- .fw_git_toplevel(project_dir)
  if (!is.null(outer)) {
    .ensure_secrets_ignored(project_dir)
    message("  Project is tracked by the enclosing git repository at ", outer)
    return(invisible(NULL))
  }

  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(project_dir)

  # git runs no fsmonitor command and no hooks while creation stages and
  # commits files it didn't write itself
  git <- function(args, ...) {
    system2("git", c("-c", "core.fsmonitor=false", "-c", "core.hooksPath=/dev/null", args), ...)
  }

  # Initialize git
  git(c("init"), stdout = FALSE, stderr = FALSE)
  message("  Initialized git repository")

  # Never stage secrets, whatever .gitignore content the caller supplied
  .ensure_secrets_ignored(project_dir)
  if (!.secrets_ignored_by_git(project_dir)) {
    warning(
      "Not making the initial commit: git does not ignore .env, which holds secrets. ",
      "Fix .gitignore, then commit.",
      call. = FALSE
    )
    return(invisible(NULL))
  }

  # Stage all files
  add_result <- git(c("add", "."), stdout = TRUE, stderr = TRUE)

  # Create initial commit with proper message formatting
  # Skip if git identity is missing to avoid hard failures
  # git config returns status 1 for an unset key. system2 warns about
  # this expected result when capturing output on some R versions.
  has_identity <- function(key) {
    value <- suppressWarnings(git(c("config", key), stdout = TRUE, stderr = FALSE))
    is.null(attr(value, "status")) && length(value) == 1L && nzchar(trimws(value))
  }
  missing_identity <- !has_identity("user.name") || !has_identity("user.email")

  if (missing_identity) {
    message("  Skipping initial commit (git user.name/user.email not set). Configure git to enable auto-commit.")
  } else {
    msg_file <- tempfile("framework_init_commit_")
    writeLines("Initial commit from Framework", msg_file)
    on.exit(unlink(msg_file), add = TRUE)

    commit_result <- git(c("commit", "-F", msg_file), stdout = TRUE, stderr = TRUE)
    status <- attr(commit_result, "status")
    if (is.null(status) || identical(status, 0)) {
      message("  Created initial commit")
    }
  }

  # Install the pre-commit hook when any check is enabled. After the initial
  # commit, which holds only the files Framework wrote, so that commit
  # doesn't need a runtime with Framework yet. git_hooks_install() reads the
  # checks from the settings.
  if (any(.hooks_enabled(.get_settings_file() %||% "settings.yml"))) {
    tryCatch({
      if (isTRUE(git_hooks_install(force = TRUE, verbose = FALSE))) {
        message("  Installed git hooks")
      }
    }, error = function(e) {
      warning("Failed to install git hooks: ", e$message)
    })
  }
}

#' Initialize renv
#' @keywords internal
.init_renv <- function(project_dir) {
  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(project_dir)

  if (requireNamespace("renv", quietly = TRUE)) {
    tryCatch({
      renv::init(bare = TRUE)
      message("  Initialized renv")
    }, error = function(e) {
      warning("Failed to initialize renv: ", e$message)
    })
  } else {
    warning("renv package not available - skipping renv initialization")
  }
}

#' Create stub files for specific project types
#' @keywords internal
.create_stub_files <- function(project_dir, type, name, author) {
  author_lines <- paste(.author_front_matter(author), collapse = "\n")

  # Presentation projects need a presentation.qmd file
  if (type == "presentation") {
    presentation_file <- file.path(project_dir, "presentation.qmd")
    presentation_content <- sprintf('---
title: %s
%s
date: "`r Sys.Date()`"
format:
  revealjs:
    theme: default
    transition: slide
    slide-number: true
    chalkboard: true
execute:
  echo: true
---

```{r}
#| label: setup
#| include: false

library(framework)
scaffold()
```

## Introduction

Welcome to your presentation!

Edit this file or create new presentations with `make_notebook(stub = "revealjs")`.

## Key Points

- Point 1
- Point 2
- Point 3

## Data Analysis

```{r}
# Load and analyze data
# data <- data_read("example")
summary(mtcars[, 1:3])
```

## Visualization

```{r}
plot(mtcars$mpg, mtcars$hp,
     xlab = "MPG", ylab = "Horsepower",
     main = "Example Plot")
```

## Conclusion

- Summary point 1
- Summary point 2
- Next steps

## Thank You!

Questions?
', .yaml_quote(name), author_lines)

    writeLines(presentation_content, presentation_file)
    message("  Created: presentation.qmd")
  }

  # Course projects might need similar stub files in the future
  # project and project_sensitive types don't need stub files
}
