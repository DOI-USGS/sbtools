context("item_replace_files")

test_that("item_replace_files passes scrape_files to the upload", {
	posted <- character()
	item <- sb_item(list(id = "abc", files = list(list(name = "setup_utils.R"))))
	local_mocked_bindings(
		item_rm_files = function(...) item,
		sbtools_POST = function(url, ...) {
			posted <<- c(posted, url)
			NULL
		}
	)
	
	item_replace_files(item, "setup_utils.R")
	item_replace_files(item, "setup_utils.R", scrape_files = TRUE)
	
	expect_match(posted[1], "&scrapeFile=false", fixed = TRUE)
	expect_false(grepl("scrapeFile", posted[2]))
})
