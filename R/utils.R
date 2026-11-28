`%||%` <- function(x, y) if (is.null(x)) y else x

# The API's rule for a slug: the name in lowercase letters and digits, the
# rest a hyphen, its accents left out.
dc_slugify <- function(name) {
  name <- dc_fold(tolower(trimws(name)))
  parts <- strsplit(name, "[^a-z0-9]+")[[1]]
  paste(parts[nzchar(parts)], collapse = "-")
}

# Latin letters with accents as their letter, as NFKD gives them; the API's
# rule leaves out what has no letter of a to z.
dc_accented <- paste0(
  "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec",
  "\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f9\u00fa\u00fb",
  "\u00fc\u00fd\u00ff\u0101\u0103\u0105\u0107\u0109\u010b\u010d\u010f\u0113",
  "\u0115\u0117\u0119\u011b\u011d\u011f\u0121\u0123\u0125\u0129\u012b\u012d",
  "\u012f\u0135\u0137\u013a\u013c\u013e\u0144\u0146\u0148\u014d\u014f\u0151",
  "\u0155\u0157\u0159\u015b\u015d\u015f\u0161\u0163\u0165\u0169\u016b\u016d",
  "\u016f\u0171\u0173\u0175\u0177\u017a\u017c\u017e\u017f\u01a1\u01b0\u01ce",
  "\u01d0\u01d2\u01d4\u01d6\u01d8\u01da\u01dc\u01df\u01e1\u01e7\u01e9\u01eb",
  "\u01ed\u01f0\u01f5\u01f9\u01fb\u0201\u0203\u0205\u0207\u0209\u020b\u020d",
  "\u020f\u0211\u0213\u0215\u0217\u0219\u021b\u021f\u0227\u0229\u022b\u022d",
  "\u022f\u0231\u0233"
)
dc_plain <- paste0(
  "aaaaaaceeeeiiiinooooouuuuyyaaacccc",
  "deeeeegggghiiiijklllnnnooorrrsssst",
  "tuuuuuuwyzzzsouaiouuuuuaagkoojgnaa",
  "aeeiioorruusthaeooooy"
)

dc_fold <- function(text) {
  text <- enc2utf8(text)
  chartr(dc_accented, dc_plain, text)
}

dc_words <- function(text) {
  words <- strsplit(trimws(text), "\\s+")[[1]]
  words[nzchar(words)]
}

dc_given <- function(value, advice) {
  if (!nzchar(value)) dc_stop("advice", advice)
}

# Text a model may send as a number too, or as null: left out.
dc_text <- function(value, key) {
  if (is.null(value) || (length(value) == 1 && is.na(value))) return(NULL)
  if (is.character(value) && length(value) == 1) return(value)
  if (is.numeric(value) && length(value) == 1) return(format(value, scientific = FALSE, trim = TRUE))
  dc_stop("advice", paste0(key, " must be text"))
}

# A whole number a model may send as a number, as text ("3") or as null: left
# out. Text that is no number is left out, as an empty one is.
dc_count <- function(value, key) {
  if (is.null(value) || (length(value) == 1 && is.na(value))) return(NULL)
  if (is.numeric(value) && length(value) == 1) {
    return(if (is.finite(value)) trunc(value) else NULL)
  }
  if (is.character(value) && length(value) == 1) {
    number <- suppressWarnings(as.numeric(trimws(value)))
    return(if (!is.na(number) && is.finite(number)) trunc(number) else NULL)
  }
  dc_stop("advice", paste0(key, " must be a whole number"))
}

dc_clamp <- function(value, fallback, low, high) {
  if (!is.null(value) && value > 0) min(max(value, low), high) else fallback
}

# A limit as the API takes it: left out when none, at most `high`.
dc_upto <- function(value, high) {
  if (!is.null(value) && value > 0) as.integer(min(value, high))
}

# An answer the tool adds keys to: a JSON object, as the spec gives every
# answer but /apis'.
dc_object <- function(answer) {
  if (is.list(answer) && (length(answer) == 0 || !is.null(names(answer)))) return(answer)
  dc_stop("decode", "Datacircle's API answered no JSON object")
}

# The JSON objects of a list.
dc_items <- function(list) {
  if (!is.list(list) || !is.null(names(list))) return(list())
  Filter(function(item) is.list(item) && !is.null(names(item)), list)
}

dc_string <- function(value) {
  if (is.character(value) && length(value) == 1 && !is.na(value)) value else ""
}

dc_name_of <- function(name, slug) {
  if (nzchar(dc_string(name))) name else slug
}

dc_brief_plans <- function(plans) {
  lapply(dc_items(plans), dc_brief, keys = dc_plan_keys)
}

# The keys of an item that hold a value.
dc_brief <- function(item, keys) {
  kept <- lapply(keys, function(key) item[[key]])
  names(kept) <- keys
  kept[!vapply(kept, is.null, logical(1))]
}

dc_quote <- function(text) {
  paste0("\"", gsub("\"", "\\\"", gsub("\\", "\\\\", text, fixed = TRUE), fixed = TRUE), "\"")
}

# The keys of each answer in the order a model reads them: what it says in
# words and its counts first, the others from A to Z, the lists last.
dc_key_order <- c(
  "about", "note", "error", "api", "slug", "provider", "total", "ranked", "offset", "rank", "plan", "score",
  "perThousand", "notFoundPerThousand", "billing", "pay", "currency", "providers", "best", "page", "sheetPage",
  "bestPage"
)
dc_lists <- c("plans", "apis")

dc_ordered <- function(value) {
  if (!is.list(value)) return(value)
  keys <- names(value)
  if (is.null(keys)) return(lapply(value, dc_ordered))
  rank <- match(keys, dc_key_order)
  list_rank <- match(keys, dc_lists)
  rank[is.na(rank) & !is.na(list_rank)] <- length(dc_key_order) + 1 + list_rank[is.na(rank) & !is.na(list_rank)]
  rank[is.na(rank)] <- length(dc_key_order)
  out <- lapply(value[order(rank, keys, method = "radix")], dc_ordered)
  out
}

# An answer as the JSON text a model reads, its keys in dc_key_order.
dc_json <- function(answer) {
  answer <- dc_ordered(answer)
  # An empty object stays an object, an empty list a list.
  if (is.list(answer) && length(answer) == 0) return("{}")
  as.character(jsonlite::toJSON(answer, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
}
