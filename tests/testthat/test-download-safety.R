# item_file_download() with the network replaced: the file list is supplied 
# and any request made is recorded.
fake_item <- structure(list(id = "abc123"), class = "sbitem")

fake_files <- function(fname, url, facet = "") {
	out <- data.frame(fname = fname, size = 1L, url = url, facet = facet)
	attr(out, "cloud") <- rep(list(list(cuid = "", key = "", title = "", 
																			useForPreview = "")), length(fname))
	out
}

test_that("the bearer token is only sent to ScienceBase hosts", {
	expect_true(all(sapply(c(
		"https://www.sciencebase.gov/catalog/file/get/abc?f=__disk__12",
		"https://api.sciencebase.gov/x", 
		"https://beta.staging.sciencebase.gov/x",
		"HTTPS://WWW.ScienceBase.GOV/x",
		"https://sciencebase.usgs.gov/manager/", 
		"https://my.usgs.gov/x"), is_token_host)))
	
	expect_false(any(sapply(c(
		"http://www.sciencebase.gov/x",
		"https://evil.example/x", 
		"https://www.sciencebase.gov.evil.example/x",
		"https://evilsciencebase.gov/x", 
		"https://www.sciencebase.gov@evil.example/x",
		"https://evil.example/?u=https://www.sciencebase.gov/",
		"https://my.usgs.gov.evil.example/",
		"www.sciencebase.gov/x", ""), is_token_host)))
})

test_that("a file url on another host is not requested", {
	requested <- character()
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...) fake_files("a.txt", "https://evil.example/a.txt"),
		get_token_header = function() stop("token header built"),
		RETRY = function(verb, url, ...) requested <<- c(requested, url)
	)
	
	expect_error(item_file_download(fake_item, dest_dir = tempfile()),
							 "not on a ScienceBase host")
	expect_length(requested, 0)
})

test_that("a ScienceBase file url is still requested", {
	requested <- character()
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...) 
			fake_files("a.txt", "https://www.sciencebase.gov/catalog/file/get/abc123?f=a"),
		get_token_header = function() httr::add_headers(),
		RETRY = function(verb, url, ...) requested <<- c(requested, url)
	)
	
	dest <- tempfile()
	out <- suppressMessages(item_file_download(fake_item, dest_dir = dest))
	
	expect_equal(requested, "https://www.sciencebase.gov/catalog/file/get/abc123?f=a")
	expect_equal(basename(out), "a.txt")
})

test_that("a file name that leaves dest_dir is refused before any request", {
	requested <- character()
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...) 
			fake_files(c("ok.txt", "../../escaped.txt", "sub\\..\\..\\escaped.txt"), 
								 "https://www.sciencebase.gov/catalog/file/get/abc123?f=a"),
		RETRY = function(verb, url, ...) requested <<- c(requested, url)
	)
	
	expect_error(item_file_download(fake_item, dest_dir = tempfile()),
							 "outside dest_dir: ../../escaped.txt, sub", fixed = TRUE)
	expect_length(requested, 0)
})

test_that("the token cache files are readable by their owner only", {
	skip_on_os("windows")
	
	old <- token_stache_path()
	on.exit(token_stache_path(old))
	
	dir <- file.path(tempfile(), "stache")
	token_stache_path(file.path(dir, "token"))
	
	stache_token("user@example.org", '{"refresh_token": "x"}')
	
	expect_equal(as.character(file.mode(file.path(dir, c("token", "username")))), 
							 c("600", "600"))
	expect_equal(as.character(file.mode(dir)), "700")
	expect_equal(readLines(file.path(dir, "token")), '{"refresh_token": "x"}')
	
	# a cache written by an earlier version is tightened on the next write
	Sys.chmod(file.path(dir, "token"), "0644")
	stache_token("user@example.org", '{"refresh_token": "y"}')
	expect_equal(as.character(file.mode(file.path(dir, "token"))), "600")
})

test_that("item_facet_download requests each unique facet as a zip archive", {
	requested <- character()
	flist <- fake_files(
		c("readme.txt", "reaches.shp", "reaches.dbf", "sites & gauges.shp"),
		"https://www.sciencebase.gov/catalog/file/get/abc123?f=x",
		facet = c("", "study_stream_reaches", "study_stream_reaches", "sites & gauges")
	)
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...) flist,
		get_token_header = function() httr::add_headers(),
		RETRY = function(verb, url, ...) requested <<- c(requested, url)
	)
	
	dest <- tempfile()
	out <- suppressMessages(item_facet_download(fake_item, dest_dir = dest))
	
	expect_equal(requested, c(
		"https://www.sciencebase.gov/catalog/file/get/abc123?facet=study_stream_reaches",
		"https://www.sciencebase.gov/catalog/file/get/abc123?facet=sites%20%26%20gauges"
	))
	expect_equal(basename(out), c("study_stream_reaches.zip", "sites & gauges.zip"))
})

test_that("item_facet_download supports explicit names and destinations and validates inputs", {
	requested <- character()
	flist <- fake_files(
		c("reaches.shp", "sites.shp"),
		"https://www.sciencebase.gov/catalog/file/get/abc123?f=x",
		facet = c("study_stream_reaches", "study_sites")
	)
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...) flist,
		get_token_header = function() httr::add_headers(),
		RETRY = function(verb, url, ...) requested <<- c(requested, url)
	)
	
	custom <- file.path(tempdir(), "custom_reaches.zip")
	out <- suppressMessages(
		item_facet_download(fake_item, names = "study_stream_reaches", destinations = custom)
	)
	expect_equal(requested,
							 "https://www.sciencebase.gov/catalog/file/get/abc123?facet=study_stream_reaches")
	expect_equal(out, path.expand(custom))
	
	expect_error(
		item_facet_download(fake_item, names = "missing_facet", dest_dir = tempdir()),
		"Item does not contain all requested facets"
	)
	expect_error(
		item_facet_download(fake_item, names = c("study_stream_reaches", "study_sites"),
												destinations = custom),
		"Length of names and destinations must be identical"
	)
})

test_that("item_facet_download refuses items without facets and path-escaping facet names", {
	requested <- character()
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...) fake_files("a.txt", "https://www.sciencebase.gov/catalog/file/get/abc123?f=a"),
		RETRY = function(verb, url, ...) requested <<- c(requested, url)
	)
	
	expect_error(item_facet_download(fake_item, dest_dir = tempfile()),
							 "Item has no attached facets")
	
	local_mocked_bindings(
		item_list_files = function(...)
			fake_files("a.shp", "https://www.sciencebase.gov/catalog/file/get/abc123?f=a",
								 facet = "../../escaped")
	)
	
	expect_error(item_facet_download(fake_item, dest_dir = tempfile()),
							 "outside dest_dir: ../../escaped", fixed = TRUE)
	expect_length(requested, 0)
})

test_that("item_facet_download checks ScienceBase host before building token header", {
	requested <- character()
	old_url <- pkg.env$url_download
	on.exit(pkg.env$url_download <- old_url, add = TRUE)
	pkg.env$url_download <- "https://evil.example/catalog/file/get/"
	
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...)
			fake_files("a.shp", "https://www.sciencebase.gov/catalog/file/get/abc123?f=a",
								 facet = "study_stream_reaches"),
		get_token_header = function() stop("token header built"),
		RETRY = function(verb, url, ...) requested <<- c(requested, url)
	)
	
	expect_error(item_facet_download(fake_item, dest_dir = tempfile()),
							 "not on a ScienceBase host")
	expect_length(requested, 0)
})

test_that("item_facet_download respects overwrite_file and preserves existing files on HTTP error", {
	dest <- tempfile()
	dir.create(dest)
	on.exit(unlink(dest, recursive = TRUE), add = TRUE)
	existing <- file.path(dest, "study_stream_reaches.zip")
	writeLines("keep", existing)
	
	called <- 0L
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...)
			fake_files("a.shp", "https://www.sciencebase.gov/catalog/file/get/abc123?f=a",
								 facet = "study_stream_reaches"),
		get_token_header = function() httr::add_headers(),
		RETRY = function(verb, url, ...) {
			called <<- called + 1L
			stop("should not request when overwrite_file is FALSE")
		}
	)
	
	expect_warning(
		suppressMessages(item_facet_download(fake_item, dest_dir = dest, overwrite_file = FALSE)),
		"exists, and overwrite is false. Skipping."
	)
	expect_equal(called, 0L)
	expect_equal(readLines(existing), "keep")
	
	local_mocked_bindings(
		RETRY = function(verb, url, ...) {
			req <- httr:::request_build(verb, url, ...)
			writeLines('{"error":"not found"}', req$output$path)
			structure(list(status_code = 404L, url = url), class = "response")
		}
	)
	
	expect_error(
		suppressMessages(item_facet_download(fake_item, dest_dir = dest, overwrite_file = TRUE)),
		"Error downloading"
	)
	expect_equal(readLines(existing), "keep")
	expect_equal(list.files(dest), "study_stream_reaches.zip")
	
	err_dest <- file.path(dest, "bad.zip")
	local_mocked_bindings(
		item_list_files = function(...)
			fake_files("a.shp", "https://www.sciencebase.gov/catalog/file/get/abc123?f=a",
								 facet = "bad")
	)
	
	expect_error(
		suppressMessages(item_facet_download(fake_item, dest_dir = dest, overwrite_file = FALSE)),
		"Error downloading"
	)
	expect_false(file.exists(err_dest))
	expect_equal(list.files(dest), "study_stream_reaches.zip")
})

test_that("timeout options in ... reach httr request_build without a 10s default cap", {
	captured_timeouts <- list()
	fake_sbitem <- structure(
		list(
			id = "abc123",
			hasChildren = FALSE,
			files = list(list(name = "a.txt", size = 1L,
												url = "https://www.sciencebase.gov/catalog/file/get/abc123?f=a")),
			facets = list(list(
				name = "study_stream_reaches",
				files = list(list(
					name = "reaches.shp",
					size = 1L,
					downloadUri = "https://www.sciencebase.gov/catalog/file/get/abc123?f=b"
				))
			))
		),
		class = "sbitem"
	)
	
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_get = function(...) fake_sbitem,
		get_token_header = function() httr::add_headers(),
		RETRY = function(verb, url, ...) {
			req <- httr:::request_build(verb, url, ...)
			captured_timeouts <<- c(captured_timeouts, list(req$options$timeout_ms))
			req
		}
	)
	
	dest <- tempfile()
	suppressMessages(item_file_download(fake_sbitem, names = "a.txt", dest_dir = dest))
	suppressMessages(item_file_download(fake_sbitem, names = "a.txt", dest_dir = dest, httr::timeout(30)))
	suppressMessages(item_facet_download(fake_sbitem, dest_dir = dest))
	suppressMessages(item_facet_download(fake_sbitem, dest_dir = dest, httr::timeout(45)))
	
	expect_null(captured_timeouts[[1]])
	expect_equal(captured_timeouts[[2]], 30000)
	expect_null(captured_timeouts[[3]])
	expect_equal(captured_timeouts[[4]], 45000)
})

test_that("item_file_download writes via temp file on success and preserves existing file on HTTP error", {
	dest <- tempfile()
	dir.create(dest)
	on.exit(unlink(dest, recursive = TRUE), add = TRUE)
	target <- file.path(dest, "a.txt")
	
	local_mocked_bindings(
		session_validate = function(...) TRUE,
		item_list_files = function(...)
			fake_files("a.txt", "https://www.sciencebase.gov/catalog/file/get/abc123?f=a"),
		get_token_header = function() httr::add_headers(),
		RETRY = function(verb, url, ...) {
			req <- httr:::request_build(verb, url, ...)
			writeLines("good payload", req$output$path)
			structure(list(status_code = 200L, url = url), class = "response")
		}
	)
	
	out <- suppressMessages(item_file_download(fake_item, names = "a.txt", dest_dir = dest))
	expect_equal(out, path.expand(target))
	expect_equal(readLines(target), "good payload")
	expect_equal(list.files(dest), "a.txt")
	
	local_mocked_bindings(
		RETRY = function(verb, url, ...) {
			req <- httr:::request_build(verb, url, ...)
			writeLines("bad payload", req$output$path)
			structure(list(status_code = 502L, url = url), class = "response")
		}
	)
	
	expect_error(
		suppressMessages(item_file_download(fake_item, names = "a.txt", dest_dir = dest,
																				overwrite_file = TRUE)),
		"Error downloading"
	)
	expect_equal(readLines(target), "good payload")
	expect_equal(list.files(dest), "a.txt")
})
