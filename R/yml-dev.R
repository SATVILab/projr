# Dev-level YAML configuration functions
# For handling the top-level "dev" key in _projr.yml

.yml_dev_get <- function(profile) {
  .yml_get(profile)[["dev"]] %||% NULL
}

.yml_dev_get_scripts <- function(profile) {
  .yml_scripts_normalize(.yml_dev_get(profile)[["scripts"]], "dev.scripts")
}

.yml_dev_get_hooks <- function(profile) {
  .yml_dev_get(profile)[["hooks"]] %||% NULL
}

# Whether development builds delete earlier build folders (`.projr/v*`,
# `.projr/dev`) after a successful run.
.yml_dev_get_clear_old_builds <- function(profile) {
  isTRUE(.yml_dev_get(profile)[["clear-old-builds"]])
}
