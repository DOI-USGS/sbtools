test_that("item_update serializes modified sbitem and unclassed sbjson", {
	captured_url <- NULL
	captured_body <- NULL

	local_mocked_bindings(
		sbtools_PUT = function(url, body, ...) {
			captured_url <<- url
			captured_body <<- body
			structure(
				list(
					url = url,
					status_code = 200L,
					headers = structure(
						list(`content-type` = "application/json;charset=UTF-8"),
						class = "insensitive"
					),
					content = charToRaw(as.character(body))
				),
				class = "response"
			)
		}
	)

	raw_json <- paste0(
		'{"id":"abc123","title":"t","citation":"old",',
		'"tags":[{"type":"Theme","name":"water"}],',
		'"systemTypes":["Folder"],"empty":[],"note":null}'
	)
	item <- as.sbitem(jsonlite::fromJSON(raw_json, simplifyVector = FALSE))
	item$citation <- "this is a test"
	item$tags <- c(item$tags, list(list(type = "Theme", name = "rivers")))

	out_sbitem <- item_update(item, item)
	body_sbitem <- as.character(captured_body)

	expect_equal(captured_url, paste0(pkg.env$url_item, "abc123"))
	expect_s3_class(out_sbitem, "sbitem")
	expect_equal(out_sbitem$citation, "this is a test")
	expect_length(out_sbitem$tags, 2)
	expect_identical(out_sbitem$systemTypes, list("Folder"))
	expect_identical(out_sbitem$empty, list())
	expect_null(out_sbitem$note)

	out_unclassed <- item_update(item, unclass(item))
	body_unclassed <- as.character(captured_body)

	expect_identical(body_sbitem, body_unclassed)
	expect_s3_class(out_unclassed, "sbitem")
	expect_equal(out_unclassed$citation, "this is a test")

	out_null <- item_update(item, list(citation = NULL))
	expect_equal(as.character(captured_body), '{"citation":null}')
	expect_s3_class(out_null, "sbitem")
	expect_true("citation" %in% names(out_null))
	expect_null(out_null$citation)

	expect_error(
		item_update(item, "not-a-list"),
		"Info must be a list of name-value pairs"
	)
})
