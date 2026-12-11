# item_file_download() with the network replaced: the file list is supplied 
# and any request made is recorded.
fake_item <- structure(list(id = "abc123"), class = "sbitem")

fake_files <- function(fname, url) {
	out <- data.frame(fname = fname, size = 1L, url = url, facet = "")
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
