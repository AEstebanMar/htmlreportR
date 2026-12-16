#' @importFrom xfun base64_uri
#' @importFrom mime guess_type
#' @noRd
embed_file <- function(input) {
    if(file.exists(input)) {
        if("gz" %in% strsplit(input, "\\.")[[1]]) {
            size <- file.info(input)$size
            file <- readBin(input, "raw", size)
            rawContent <- memDecompress(file, type = "gzip")
            b64 <- xfun::base64_encode(rawContent)
            type <- mime::guess_type(input)
            b64_uri <- paste0("data:", type, ";base64,", b64)
        }else{
            b64_uri <- xfun::base64_uri(input)
        }
    } else {
        b64_uri <- xfun::base64_encode(input)
    }
    return(b64_uri)
}

#' @noRd
split_str <- function(string, split = NULL) {
  if (is.null(split))
    stop("split character must be specifyed")
  if (is.null(string)) return(NULL)  
  if (nchar(string) <= 1) return(NULL)  

  splitted_str <- unlist(strsplit(string, split = split))
  return(splitted_str)
}

#' @noRd
check_numeric_fields <- function(table_data){
    n_columns <- unlist(lapply(table_data,
                 function(vector) all(grepl("^-?\\d*\\.?\\d+$", vector))))
    names(n_columns) <- NULL
    return(n_columns)   
} 

#' @noRd
paste_tag <- function(vec, tag) {
    paste0("<", tag, "> ", vec, " </", tag, ">")
}

#' @noRd
update_options <- function(ref, sub){
    for(opt in names(sub)) {
        ref[opt] <- sub[opt]    
    }
    return(ref)
}

#' replace_paired_mark
#'
#' Recursively replaces paired marks in a string.
#'
#' @importFrom stringr str_match_all str_escape
#' @param string String to edit
#' @param pattern Pattern to recursively replace
#' @param replace Vector containing, in that order, expression that will replace
#' the first paired element and the second paired element
#'
#' @return Modified string.
#' @export
#' @examples
#' example_string <- "** This should be in bold **"
#' pattern <- "(\\*\\*+?)([- \\w]+)(\\*\\*+?)"
#' replace_paired_mark(example_string, pattern, c("<strong>", "</strong>"))

replace_paired_mark <- function(string, pattern, replace) {
    if(grepl(pattern, string, perl = TRUE)) {
    text <- stringr::str_match_all(string, pattern)[[1]]
        for(i in seq(nrow(text))) {
            string <- gsub(pattern = stringr::str_escape(text[i, 1]),
                           x = string, replacement = paste0(replace[1],
                                                        text[i, 3], replace[2]))
        }   
    }
    return(string)
}

#' make_html_list
#'
#' Take an input vector or list and use it to build an html list of specified
#' type
#'
#' @importFrom utils head
#' @param list_content Vector or list of elements with which to build the list
#' @param list_levels Vector or list defining nesting levels. Default NULL
#' @param list_types Vector or list with types to assign to each element ("ul"
#' for unordered or "ol" for ordered).' If not supplied, default_type will
#' determine list type for each element. Default NULL
#' @param default_type List type to default if list_types is undefined, "ul"
#' for unordered or "ol" for ordered. Default "ul"
#'
#' @returns Formatted html list ready to render.
#' @export
#' @examples
#' content <- c("One", "Two", "Three")
#' make_html_list(list_content = content)

make_html_list <- function(list_content, list_levels = NULL, list_types = NULL,
                           default_type = "ul") {
    list_df <- .prepare_standard_triplet_df(list_content = list_content,
                                            list_levels = list_levels,
                                            list_types = list_types,
                                            default_type = default_type)
    html_list <- vector(mode = "list", length = nrow(list_df))
    for(row in seq(nrow(list_df))) {
        current_row <- list_df[row, , drop = FALSE]
        content <- current_row$content
        level <- current_row$level
        type <- current_row$type
        html_content <- paste0("<li>", content, "</li>")
        if(row != 1) {
            last_level <- list_df[row - 1, ]$level
        } else {
            last_level <- 0
            nest_stack <- NULL
        }
        html_tag <- NULL
        if(level != last_level) {
            diff <- level - last_level
            reps <- abs(diff)
            if(diff > 0) {
                nest_stack <- c(nest_stack, type)
                slash <- NULL
            }
            html_tag <- paste0(rep(nest_stack[length(nest_stack)],
                               reps), ">\n")
            if(diff < 0) {
                nest_stack <- head(nest_stack, -reps)
                slash <- "/"
            }
            html_tag <- paste0("<", slash, html_tag, collapse = "")
        }
        html_list[[row]] <- paste0(html_tag, html_content, collapse = "\n")
    }
    html_list <- paste0(html_list, collapse = "\n")
    if(length(nest_stack) > 0) {
        html_final_tag <- paste0("</", rev(nest_stack), ">\n",
                                     collapse = "")
        html_list <- paste(html_list, html_final_tag, sep = "\n")
    }
    return(html_list)
}

#' .prepare_standard_triplet_df
#'
#' Build triplet data frame for make_html_list function from three vectors.
#' User should NEVER have to worry about this function
#'
#' @inheritParams make_html_list
#'
#' @returns Data frame of contents, levels and types, ready for make_html_list.
#' @noRd

.prepare_standard_triplet_df <- function(list_content, list_levels = NULL,
                                         list_types = NULL,default_type = "ul"){
    if(is.null(list_levels)) {
        list_levels <- rep(1, length(list_content))
    }
    if(is.null(list_types)) {
        list_types <- rep(default_type, length(list_content))
    }
    standard_triplet_df <- data.frame(content = list_content,
                                      level = list_levels, type = list_types)
    return(standard_triplet_df)
}

#' .add_id_column
#'
#' takes hash_vars, looks for a specific table, and adds its ID in a new
#' column. Private method, use at your own risk.
#'
#' @param id hash_vars ID of table to process
#' @param hash_vars plotter hash_vars slot
#' @param add_colnames A boolean. Controls colnames handling.
#'   * `TRUE`: tables' colnames are treated as such.
#'   * `FALSE` (the default): tables' first row is moved to colnames.
#' @param from_id_name Name of column that contains original hash_vars IDs,
#' to trace their origin. If NULL, this column will not be added.
#' @noRd

.add_id_column <- function(id, hash_vars, from_id_name, add_colnames = FALSE) {
    table <- hash_vars[[id]]
    if(add_colnames) {
        table <- row_to_header(table)
    }
    table[from_id_name] <- id
    return(table)
}

#' parse_paths
#'
#' takes a vector of comma-separated paths and parses it so files can be loaded.
#' If any of the paths contain wildcards, they will be expanded.
#'
#' @param string String containing paths to expand.
#' @returns Every path found with provided expression.
#' @examples
#' dir <- file.path(find.package("htmlreportR"), "tests/*")
#' parse_paths(dir)
#' @export

parse_paths <- function(string) {
    expanded_paths <- NULL
    if(!is.null(string)) {
        expanded_paths <- list()
        for(path in strsplit(string, ",")[[1]]) {
            if(grepl("\\*", path)) {
                globbed_path <- Sys.glob(path)
            } else {
                globbed_path <- path
            }
            if(length(globbed_path) < 1) {
                warning("Expression \"", path, "\" expanded to 0 files.")
            }
            expanded_paths <- c(expanded_paths, globbed_path)
        }
        expanded_paths <- paste(expanded_paths, collapse = ",")
    }
    return(expanded_paths)
}

#' row_to_header
#'
#' turns a row of the input data frame and turns it into its colnames, and then
#' removes the actual row.
#'
#' @param data_frame Data frame to manipulate.
#' @param row An integer. Row to set as new columns and remove from data frame.
#' @returns The modified data frame.
#' @examples
#' row_to_header(head(mtcars))
#' @export

row_to_header <- function(data_frame, row = 1) {
    colnames(data_frame) <- data_frame[row, ]
    data_frame <- data_frame[-row, , drop = FALSE]
    return(data_frame)
}

#' header_to_row
#'
#' turns colnames of a data frame into a new row
#'
#' @param data_frame Data frame to manipulate.
#' @param name A string (optional). Name for new row.
#' @returns The modified data frame.
#' @examples
#' header_to_row(tail(mtcars), "example")
#' @export

header_to_row <- function(data_frame, name = NULL) {
    res <- rbind(colnames(data_frame), data_frame)
    colnames(res) <- NULL
    if(!is.null(name)) rownames(res)[1] <- name
    return(res)
}

#' col_to_rownames
#'
#' turns a column of the input data frame and turns it into its rownames, and
#' then removes the actual column.
#'
#' @param data_frame Data frame to manipulate.
#' @param col An integer. Col to set as new rowumns and remove from data frame.
#' @returns The modified data frame.
#' @examples
#' col_to_rownames(tail(mtcars))
#' @export

col_to_rownames <- function(data_frame, col = 1) {
    rownames(data_frame) <- data_frame[, col]
    data_frame <- data_frame[, -col, drop = FALSE]
    return(data_frame)
}

#' rownames_to_col
#'
#' turns rownames of a data frame into a new column
#'
#' @param data_frame Data frame to manipulate.
#' @param name A string (optional). Name for new column.
#' @returns The modified data frame.
#' @examples
#' rownames_to_col(tail(mtcars), name = "example")
#' @export

rownames_to_col <- function(data_frame, name = NULL) {
    res <- cbind(rownames(data_frame), data_frame)
    rownames(res) <- NULL
    if(!is.null(name)) colnames(res)[1] <- name
    return(res)
}

#' @noRd
.read_table <- function(file, header, sep, quote) {
    message("Reading file ", file)
    res <- NULL
    if (!file.exists(file)) {
        warning(sprintf("The file %s does not exist", file))
    } else if (file.size(file) == 0) {
        warning(sprintf("The file %s is empty", file))
    } else {
        res <- utils::read.table(file, header = header, sep = sep, quote = quote)
    }
    return(res)
}

#' write_standard_json
#'
#' A wrapper for 'jsonlite''s write_json that follows the JSON format
#'
#' @importFrom jsonlite write_json
#' @param x Object to encode in standard JSON format and write to disk.
#' @param path Path where object will be written.
#' @param auto_unbox Do not add new brackets in length-1 arrays (basically
#' do not modify single values)
#' @param null How null values will be encoded. 'jsonlite' encodes them as
#' R lists by default.
#' @param ... Other arguments passed to write_json (which are in turn passed to
#' toJSON).
#' @returns NULL
#' @examples
#' tmp <- tempfile()
#' object <- list(key = "value")
#' write_standard_json(object, tmp)
#' unlink(tmp)
#' @export
#' @details
#' 'jsonlite' is the most commonly used R library to manipulate json objects.
#' However, its default arguments when transforming an object to JSON format
#' assume some R-specific transformations need to be done. This wrapper
#' updates those arguments so the json is not modified in unexpected ways by
#' default, but still allows the user to customise them.

write_standard_json <- function(x, path, auto_unbox = TRUE, null = "null", ...) {
    write_json(x = x, path = path, auto_unbox = TRUE, null = null, ...)
}

#' make_top_n_expression_table
#'
#' Get top N expressed features in dataset, and then calculate
#' percentage of reads for that feature that correspond to each sample.
#' taking into account the variablity between them
#' @param count_data Expression data
#' @param n Top genes to select
#' @return Table with percentages of top N of features that belong to each
#' sample
#' @examples
#'  \dontrun{
#'    make_top_n_expression_table(count_data, 5)
#'  }
#' @export

make_top_n_expression_table <- function(count_data, n = 5) { # Receives samples as rows and features as columns
    top_n_index <- order(colSums(count_data), decreasing = TRUE)[1:n]
    top_n_count <- count_data[, top_n_index] # subsets top N features
    sample_totals <- rowSums(count_data)
    top_n_perc <- apply(top_n_count, 2, function(x) round(x / sample_totals * 100, 3))
    return(top_n_perc)
}

#' defactor_df
#'
#' Convert a factor data frame to a data frame of plain values.
#' @param data_frame Factor data frame to convert.
#' @param aux_func Function to apply to de-factored elements. Default: `as.numeric`
#' @return An "defactored" data frame.
#' @examples
#' example <- data.frame(factor(letters[1:10]), factor(LETTERS[1:10]))
#' defactor_df(example)
#' @export

defactor_df <- function(data_frame, aux_func = as.character) {
    row_names <- rownames(data_frame) # instead of level codes
    res <- lapply(data_frame, .factor_to_values, aux_func = aux_func)
    res <- data.frame(res, row.names = row_names)
    return(res)
}


.factor_to_values <- function(factor, aux_func) {
    values <- aux_func(levels(factor))[factor]
    return(values)
}


#' factor_to_dict
#'
#' Convert a factor into a dictionary where each element corresponds to
#' one of the factor levels. The list names are the factor levels, and
#' each element contains the corresponding level as a character string.
#'
#' @param factor A factor vector 
#' @return A dictionary (named list) containing the factor levels as character 
#' strings. The names of the list correspond to the factor levels.
#' @examples
#' example <- factor(letters[1:5])
#' factor_to_dict(example)
#' @export

factor_to_dict <- function(factor) {
    dict <- vector(mode = "list", length = length(levels(factor)))
    names(dict) <- levels(factor)
    elements <- unique(factor)[seq_along(levels(factor))]
    for(level in seq_along(dict)) {
        dict[[level]] <- as.character(elements[level]) # dict[[level]] <- as.numeric(elements[level])?
    }
    return(dict)
}


#' dict_to_legend
#'
#' Convert a dictionary (named list) into a character vector suitable
#' for use as a legend. Each element combines the dictionary name and
#' its corresponding value, separated by a colon.
#'
#' @param dict A dictionary containing the keys and their corresponding values.
#' @return A character vector where each element represents a dictionary
#' entry in the format "name: value".
#' @examples
#' dict <- list(a = "a", b = "b", c = "c")
#' dict_to_legend(dict)
#' @export

dict_to_legend <- function(dict) {
    legend <- vector(mode = "character", length = length(dict))
    for(i in seq_along(dict)) {
        legend[i] <- paste(names(dict[i]), dict[i], sep = ": ")
    }
    return(legend)
}

