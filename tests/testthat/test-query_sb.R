test_that("query_sb forwards lq without requiring q", {
	captured_query <- NULL
	fake_response <- structure(
		list(
			url = "https://www.sciencebase.gov/catalog/items/",
			status_code = 200L,
			headers = structure(list(`content-type` = "application/json;charset=UTF-8"), class = "insensitive"),
			content = charToRaw('{"total":1,"items":[{"id":"abc123","title":"Flood and Earthquake"}]}')
		),
		class = "response"
	)

	local_mocked_bindings(
		sbtools_GET = function(url, ..., query) {
			captured_query <<- query
			fake_response
		}
	)

	res <- query_sb(list(lq = "flood AND earthquake", browseType = "Map Service"), limit = 100)

	expect_equal(captured_query$lq, "flood AND earthquake")
	expect_false("q" %in% names(captured_query))
	expect_equal(captured_query$filter, "browseType=Map Service")
	expect_equal(captured_query$max, 100)
	expect_length(res, 1)
	expect_s3_class(res[[1]], "sbitem")
	expect_equal(res[[1]]$id, "abc123")
})
