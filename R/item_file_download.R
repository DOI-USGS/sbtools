#' Download files attached to item
#'
#' Function to downlod files attached to an item on SB. Either files can be
#' specified directly using the \code{names} and \code{destinations} parameters,
#' or a \code{dest_dir} can be supplied where all attached files will be written
#' with the names as stored on SB.
#'
#' @template manipulate_item
#' @param names String vector list of file names attached to item that you wish
#'   to download.
#' @param destinations String vector list of destinations for requested files.
#'   Must be same length as \code{names}
#' @param dest_dir A directory path for saving files when \code{names} destinations 
#' parameter is not specified.
#' @param overwrite_file Boolean indicating if file should be overwritten if it
#'   already exists locally
#'   
#' @return Character vector of full paths to local files 
#'
#' @examples \dontrun{
#'
#' #downloads all files attached to this item
#' item_file_download('627f1572d34e3bef0c9a30d8', dest_dir=tempdir())
#'
#' #downloads a specific file attached to this item
#' item_file_download('627f1572d34e3bef0c9a30d8', names='example.txt',
#' 		destinations=file.path(tempdir(), 'out.txt'))
#' 		
#' }
#' @export
item_file_download = function(sb_id, ..., names, destinations, 
															dest_dir = getwd(), 
															overwrite_file = FALSE){
	
	sb_id = as.sbitem(sb_id)
	
	if(!session_validate())
		stop('Session state is invalid, please re-authenticate')

	flist <- item_list_files(sb_id, recursive = FALSE, fetch_cloud_urls = FALSE, ...)
	
	if(nrow(flist) < 1)
		stop(sb_id$id, ':Item has no attached files')
	
	if(missing(names)) {
		
		names <- flist$fname

	} else {
		
		if(!missing(destinations) && length(names) != length(destinations))
				stop('Length of names and destinations must be identical')

	}

	if(!all(names %in% flist$fname)) stop(sb_id$id, 'Item does not contain all requested files')
	
	if(missing(destinations)) {
		check_dest_escapes(sb_id$id, names)
		
		destinations <- file.path(dest_dir, names)
	}
	
	flist <- merge(cbind(flist, do.call(rbind.data.frame, attr(flist, "cloud"))), 
								 data.frame(fname=names, dest=destinations))

	for(i in seq_len(nrow(flist))) {
		message(paste("downloading file", flist[i,]$dest))
		
		if(flist[i, ]$cuid != "") {
			
			if(!exists("gql")) gql <- httr::handle(url = pkg.env$graphql_url)
			
			message("retrieving S3 URL")
			
			flist[i, ]$url <- get_cloud_download_url(flist[i, c("cuid", "key", "title", "useForPreview")], 
																							 gql)[[1]]$getS3DownloadUrl$downloadUri[1]
			
			download_disk_file(flist[i, ]$url, flist[i, ]$dest, overwrite_file, ...,
												 use_token = FALSE)
			
		} else {
			
			download_disk_file(flist[i, ]$url, flist[i, ]$dest, overwrite_file, ...,
												 use_token = TRUE)
		}
	}

	return(path.expand(flist$dest))
}

#' Download facet collections attached to item as zip archives
#'
#' Downloads one or more extension facets attached to a ScienceBase item as
#' single \code{.zip} archives using the ScienceBase facet download service.
#' Either facets can be specified directly using the \code{names} and
#' \code{destinations} parameters, or a \code{dest_dir} can be supplied where
#' all attached facets will be written as \code{<facet>.zip}.
#'
#' @template manipulate_item
#' @param names Character vector of facet names attached to the item that you
#'   wish to download. Defaults to all facets on the item.
#' @param destinations Character vector of destination file paths for requested
#'   facets. Must be the same length as \code{names}.
#' @param dest_dir A directory path for saving zip archives when
#'   \code{destinations} is not specified.
#' @param overwrite_file Boolean indicating if file should be overwritten if it
#'   already exists locally.
#'
#' @return Character vector of full paths to local zip files.
#'
#' @examples \dontrun{
#'
#' # downloads all facet collections attached to this item
#' item_facet_download('5f6a285d82ce38aaa244912e', dest_dir = tempdir())
#'
#' # downloads a specific facet collection to a custom path
#' item_facet_download('5f6a285d82ce38aaa244912e',
#'   names = 'study_stream_reaches',
#'   destinations = file.path(tempdir(), 'reaches.zip'))
#'
#' }
#' @export
item_facet_download <- function(sb_id, ..., names, destinations,
																dest_dir = getwd(),
																overwrite_file = FALSE) {
	
	sb_id <- as.sbitem(sb_id)
	
	if(!session_validate())
		stop('Session state is invalid, please re-authenticate')
	
	flist <- item_list_files(sb_id, recursive = FALSE, fetch_cloud_urls = FALSE, ...)
	
	facets <- unique(flist$facet[!is.na(flist$facet) & nzchar(flist$facet)])
	
	if(length(facets) < 1)
		stop(sb_id$id, ':Item has no attached facets')
	
	if(missing(names))
		names <- facets
	
	if(!missing(destinations) && length(names) != length(destinations))
		stop('Length of names and destinations must be identical')
	
	if(!all(names %in% facets))
		stop(sb_id$id, 'Item does not contain all requested facets')
	
	if(length(names) == 0)
		return(character(0))
	
	if(missing(destinations)) {
		check_dest_escapes(sb_id$id, names)
		
		zip_names <- ifelse(grepl("\\.zip$", names, ignore.case = TRUE),
												names, paste0(names, ".zip"))
		destinations <- file.path(dest_dir, zip_names)
	}
	
	encoded_names <- vapply(names, utils::URLencode, character(1), reserved = TRUE)
	urls <- paste0(pkg.env$url_download, sb_id$id, "?facet=", encoded_names)
	
	for(i in seq_along(urls)) {
		message(paste("downloading facet", destinations[i]))
		download_disk_file(urls[i], destinations[i], overwrite_file, ...,
											 use_token = TRUE)
	}
	
	return(path.expand(destinations))
}

# Names come from item metadata; a ".." segment would write outside dest_dir.
check_dest_escapes <- function(id, names) {
	escapes <- vapply(strsplit(names, "[/\\\\]"), function(p) ".." %in% p, logical(1))
	if(any(escapes))
		stop(id, ": file name would be written outside dest_dir: ",
				 paste(names[escapes], collapse = ", "))
}

download_disk_file <- function(url, dest, overwrite_file, ..., use_token = TRUE) {
	if(use_token && !is_token_host(url))
		stop("file url is not on a ScienceBase host, not requesting it: ", url)
	
	if(file.exists(dest) && !overwrite_file) {
		warning(paste(basename(dest), "exists, and overwrite is false. Skipping."))
		return(invisible(NULL))
	}
	
	tmp <- tempfile(tmpdir = dirname(dest))
	on.exit(if(file.exists(tmp)) unlink(tmp), add = TRUE)
	
	tryCatch({
		if(use_token) {
			resp <- RETRY("GET", url = url, ...,
										write_disk(tmp, overwrite = TRUE),
										httr::progress(), get_token_header())
		} else {
			resp <- RETRY("GET", url = url, ...,
										write_disk(tmp, overwrite = TRUE),
										httr::progress())
		}
		if(inherits(resp, "response") && httr::http_error(resp)) {
			httr::stop_for_status(resp)
		}
		if(file.exists(tmp)) {
			if(!file.rename(tmp, dest) &&
				 !file.copy(tmp, dest, overwrite = overwrite_file)) {
				stop("Failed to move downloaded file to ", dest)
			}
		}
	}, error = function(e) {
		stop(paste("Error downloading", dest, "Original error: \n", e))
	})
}

# TRUE if url is https on a host that may receive the session's bearer token.
# A file url comes from item metadata, which any ScienceBase user can write.
is_token_host <- function(url) {
	u <- httr::parse_url(url)
	
	if(is.null(u$scheme) || is.null(u$hostname)) return(FALSE)
	
	tolower(u$scheme) == "https" &&
		grepl("^(([a-z0-9-]+\\.)*sciencebase\\.gov|sciencebase\\.usgs\\.gov|my\\.usgs\\.gov)$",
					tolower(u$hostname))
}
