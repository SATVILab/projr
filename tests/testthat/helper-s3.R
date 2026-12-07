# These tests need an S3-compatible server. Set PROJR_TEST_S3_ENDPOINT (for
# example a moto or MinIO server); they create their own buckets. To test an
# existing bucket instead (for example on Hugging Face, where buckets are made
# in the web interface), also set PROJR_TEST_S3_BUCKET: each test then works
# under a fresh prefix in that bucket and deletes it afterwards. Credentials
# come from AWS_ACCESS_KEY_ID and AWS_SECRET_ACCESS_KEY.
.test_s3_bucket <- function(env = parent.frame()) {
  endpoint <- Sys.getenv("PROJR_TEST_S3_ENDPOINT")
  testthat::skip_if(!nzchar(endpoint), "PROJR_TEST_S3_ENDPOINT is not set")
  testthat::skip_if_not_installed("paws.storage")
  existing <- Sys.getenv("PROJR_TEST_S3_BUCKET")
  if (!nzchar(Sys.getenv("AWS_ACCESS_KEY_ID"))) {
    withr::local_envvar(
      AWS_ACCESS_KEY_ID = "test",
      AWS_SECRET_ACCESS_KEY = "test",
      .local_envir = env
    )
  }
  id <- gsub("-", "", uuid::UUIDgenerate())
  target <- list(
    bucket = if (nzchar(existing)) existing else paste0("projr-", id),
    endpoint = endpoint,
    region = "us-east-1"
  )
  if (nzchar(existing)) {
    target$scope <- paste0("projr-test/", id)
    withr::defer(
      .with_s3_target(target, .s3_delete_prefix(target$scope)),
      envir = env
    )
  } else {
    target$scope <- ""
    .s3_client(target)$create_bucket(Bucket = target$bucket)
  }
  target
}

# A key inside this test's scope.
.test_s3_k <- function(target, ...) {
  .s3_key(target$scope, ...)
}

.test_s3_keys <- function(target, prefix = "") {
  .with_s3_target(target, sort(.s3_list_rel(prefix)))
}
