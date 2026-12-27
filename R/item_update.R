#' @title Update a SB item with new metadata
#'
#' @template manipulate_item
#' @param info list of metadata info (key-value pairs) to change on the item,
#' or a modified \code{\link{sbitem}} object
#'
#' @return An object of class \code{sbitem}
#'
#' @import httr
#' @import jsonlite
#'
#' @description 
#' Updates metadata associated with a ScienceBase item based on 
#' supplied list of new or updated metadata elements.
#'
#' @details
#' An \code{\link{sbitem}} object is a list containing the item's \code{sbjson}.
#' To edit any top-level or nested attribute, retrieve the item with
#' \code{\link{item_get}}, modify the list elements, and pass
#' \code{unclass(item)} (or the modified \code{sbitem} directly) as \code{info}.
#' Passing a named list updates only the supplied keys. Assigning \code{NULL}
#' to a field removes that key from an R list. Passing
#' \code{list(field = NULL)} serializes JSON \code{null}. Because
#' \code{jsonlite::toJSON()} runs with \code{auto_unbox = TRUE}, keep length-1
#' JSON arrays as length-1 lists (such as \code{list("Data")}).
#' 
#' @examples \dontrun{
#' res <- item_create(user_id(), "item-to-update") 
#' out <- item_update(res, list(title = "item-updated"))
#' out$title
#'
#' # Fetch full sbjson, edit any field, and update the item
#' item <- item_get(res)
#' item$citation <- "this is a test"
#' item_update(item, unclass(item))
#' }
#' @export
item_update = function(sb_id, info, ...){
	
	item <- as.sbitem(sb_id)
	is_info_list(info)
	if (is.sbitem(info)) {
		info <- unclass(info)
	}
	
	r = sbtools_PUT(url = paste0(pkg.env$url_item, item$id), 
									body = toJSON(info, auto_unbox = TRUE, null='null'),
									..., accept_json())
	
	# catch 405, which is, I think, expired login
	if ('errors' %in% names(content(r))) {
	  stop(content(r)$errors$message)
	}
	return(as.sbitem(content(r)))
}

is_info_list <- function(x) {
	if (!is.list(x)) {
		stop('Info must be a list of name-value pairs that can be serialized into JSON', call. = FALSE)
	}
}
