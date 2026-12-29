# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## File Name: irtc_score.R
## Part of the IRTC package
## Score raw multiple-choice responses against an answer key (0/1) or a
## partial-credit key file (full=2 / partial=1 / other=0), or map
## responses to arbitrary scores through a scoring rules table. Both the
## key and the rules may be supplied as file paths in any format
## supported by irtc_read().

irtc_score <- function(resp, key=NULL, rules=NULL, na_as_wrong=FALSE,
    sheet=1)
{
    is_irtc_data <- inherits(resp, "irtc_data")
    recode_map <- NULL
    if (is_irtc_data) {
        data_obj <- resp
        resp <- data_obj$resp
        ## irtc_read() may have recoded categories to consecutive 0-based
        ## scores. The answer key is written in the coding of the user's own
        ## file, so translate it back through that map before matching.
        recode_map <- data_obj$recode_map
    } else if (is.matrix(resp) || is.data.frame(resp)) {
        resp <- as.data.frame(resp, stringsAsFactors=FALSE)
    } else {
        irtc_stop(code="E201",
            en="'resp' must be an irtc_data object, data frame or matrix.",
            zh="\u53c2\u6570 'resp' \u5fc5\u987b\u662f irtc_data \u5bf9\u8c61\u3001data.frame \u6216 matrix\u3002",
            fix_en="Read the data first, e.g. resp <- irtc_read(\"data.xlsx\").",
            fix_zh="\u8bf7\u5148\u8bfb\u5165\u6570\u636e\uff0c\u4f8b\u5982 resp <- irtc_read(\"data.xlsx\")\u3002",
            class="irtc_error_data_format")
    }
    if (is.null(key) && is.null(rules)) {
        irtc_stop(code="E202",
            en="Either 'key' (answer key) or 'rules' (scoring table) is required.",
            zh="\u5fc5\u987b\u63d0\u4f9b 'key'\uff08\u7b54\u6848\u952e\uff09\u6216 'rules'\uff08\u8ba1\u5206\u89c4\u5219\u8868\uff09\u4e4b\u4e00\u3002",
            fix_en=paste0("Example: irtc_score(resp, key=c(Q1=\"A\", ",
                "Q2=\"C\", ...))."),
            fix_zh=paste0("\u793a\u4f8b\uff1airtc_score(resp, key=c(Q1=\"A\", ",
                "Q2=\"C\", ...))\u3002"),
            class="irtc_error_scoring")
    }

    ## file-path inputs: read the key / rules table first
    partial_map <- NULL
    if (irtc_score_is_path(key)) {
        parsed <- irtc_score_read_key(key, sheet=sheet)
        key <- parsed$key
        partial_map <- parsed$partial
    }
    if (irtc_score_is_path(rules)) {
        rules <- irtc_score_read_rules(rules, sheet=sheet)
    }

    ## Resolve positional keys before the per-item translation.
    if (is.null(rules)) key <- irtc_score_bind_key(resp, key)
    if (!is.null(recode_map)) {
        tr <- irtc_score_apply_recode(key, partial_map, rules, recode_map)
        key <- tr$key
        partial_map <- tr$partial
        rules <- tr$rules
    }

    if (!is.null(rules)) {
        scored <- irtc_score_rules(resp, rules)
        score_info <- list(
            scored_items=unique(as.character(as.data.frame(rules)$item)),
            partial_items=irtc_score_rules_multi(rules))
    } else {
        scored <- irtc_score_key(resp, key, na_as_wrong=na_as_wrong,
            partial=partial_map)
        p_items <- if (is.null(partial_map)) character(0) else
            names(partial_map)[lengths(partial_map) > 0L]
        score_info <- list(scored_items=names(scored$key),
            partial_items=p_items)
    }

    score_info$scoring_version <- as.character(utils::packageVersion("IRTC"))
    score_info$scoring_revision <- 1L
    if (is_irtc_data) {
        data_obj$resp <- scored$resp
        data_obj$log <- rbind(data_obj$log, scored$log)
        data_obj$score_info <- score_info
        return(data_obj)
    }
    out <- scored$resp
    attr(out, "scoring_log") <- scored$log
    attr(out, "score_info") <- score_info
    out
}

## Translate answers written in the data file's original category coding into
## the consecutive 0-based coding irtc_read() produced. `map` is a named list:
## map[[item]] holds the original categories in ascending order, so an original
## value v becomes match(v, map[[item]]) - 1.
##
## Answers that do not appear among an item's observed categories cannot be
## translated. That is either a wrong key or an option nobody chose; both make
## every response to that item score 0, so it is reported rather than applied.
irtc_score_recode_answer <- function(item, answers, map, unmatched)
{
    categories <- map[[item]]
    if (is.null(categories) || length(answers) == 0L) {
        return(list(answers=answers, unmatched=unmatched))
    }
    original <- suppressWarnings(as.numeric(irtc_score_normalize(answers)))
    idx <- match(original, categories)
    bad <- is.na(idx) & !is.na(answers)
    if (any(bad)) {
        unmatched <- c(unmatched, stats::setNames(
            list(as.character(answers)[bad]), item))
    }
    ## A raw code absent from the map can itself be a valid zero-based
    ## index. Keep it missing so it cannot match an observed response.
    out <- as.character(idx - 1L)
    list(answers=out, unmatched=unmatched)
}

## Apply the recode map to a key, its partial-answer lists and a rules table.
irtc_score_apply_recode <- function(key, partial, rules, map)
{
    unmatched <- list()
    if (!is.null(key) && !is.null(names(key))) {
        key <- unlist(key)
        for (item in intersect(names(key), names(map))) {
            r <- irtc_score_recode_answer(item, key[[item]], map, unmatched)
            key[[item]] <- r$answers
            unmatched <- r$unmatched
        }
    }
    if (!is.null(partial)) {
        for (item in intersect(names(partial), names(map))) {
            r <- irtc_score_recode_answer(item, partial[[item]], map, unmatched)
            partial[[item]] <- r$answers
            unmatched <- r$unmatched
        }
    }
    if (!is.null(rules)) {
        rules <- as.data.frame(rules, stringsAsFactors=FALSE)
        if (all(c("item", "response") %in% colnames(rules))) {
            rules$item <- as.character(rules$item)
            rules$response <- as.character(rules$response)
            for (item in intersect(unique(rules$item), names(map))) {
                sel <- rules$item %in% item
                r <- irtc_score_recode_answer(item, rules$response[sel], map,
                    unmatched)
                rules$response[sel] <- r$answers
                unmatched <- r$unmatched
            }
        }
    }
    if (length(unmatched) > 0L) {
        items <- names(unmatched)
        detail <- paste0(items, "=",
            vapply(unmatched, function(z) paste(z, collapse="/"), character(1L)))
        irtc_warn(code="W205",
            en=paste0("Answer(s) not among the responses actually given for ",
                "the item, so nobody can score correct on them: ",
                paste(detail, collapse=", "), "."),
            zh=paste0("\u4ee5\u4e0b\u7b54\u6848\u5728\u8be5\u9898\u7684\u5b9e\u9645\u4f5c\u7b54\u4e2d\u4ece\u672a\u51fa\u73b0\uff0c",
                "\u56e0\u6b64\u6ca1\u6709\u4efb\u4f55\u4eba\u4f1a\u88ab\u5224\u4e3a\u7b54\u5bf9\uff1a",
                paste(detail, collapse="\u3001"), "\u3002"),
            fix_en=paste0("Check the answer key against the codes used in the ",
                "data file. Write the key in the file's own coding; irtc_read() ",
                "may have renumbered the categories, and the key is translated ",
                "back automatically."),
            fix_zh=paste0("\u8bf7\u6838\u5bf9\u7b54\u6848\u952e\u4e0e\u6570\u636e\u6587\u4ef6\u4e2d\u7684\u9009\u9879\u7f16\u7801\u3002",
                "\u7b54\u6848\u952e\u5e94\u6309\u6570\u636e\u6587\u4ef6\u81ea\u8eab\u7684\u7f16\u7801\u4e66\u5199\uff1b",
                "irtc_read() \u53ef\u80fd\u5df2\u91cd\u7f16\u7c7b\u522b\u7f16\u53f7\uff0c\u7a0b\u5e8f\u4f1a\u81ea\u52a8\u6362\u7b97\u3002"),
            class="irtc_warning_scoring", data=list(unmatched=unmatched))
    }
    list(key=key, partial=partial, rules=rules)
}

## Is this argument a file path rather than an in-memory key/rules object?
irtc_score_is_path <- function(x)
{
    is.character(x) && length(x) == 1L && is.null(names(x)) &&
        !is.na(x) &&
        (file.exists(x) || grepl(
            "\\.(xlsx|xls|csv|tsv|txt|dat|sav|zsav|por|dta|sas7bdat|xpt)$",
            tolower(x)))
}

## Items whose scoring rules award more than two distinct score levels.
irtc_score_rules_multi <- function(rules)
{
    rules <- as.data.frame(rules, stringsAsFactors=FALSE)
    if (!all(c("item", "score") %in% colnames(rules))) return(character(0))
    sc <- suppressWarnings(as.numeric(as.character(rules$score)))
    items <- unique(rules$item)
    multi <- vapply(items, function(it) {
        max(sc[rules$item == it], na.rm=TRUE) >= 2
    }, logical(1L))
    as.character(items[multi])
}

## Normalise a raw response value: trim, upper-case, convert full-width
## characters (e.g. \uff21 -> A, \uff11 -> 1) to half-width.
irtc_score_normalize <- function(x)
{
    x <- trimws(as.character(x))
    fw <- c("\uff21\uff22\uff23\uff24\uff25\uff26\uff27\uff28",
        "\uff41\uff42\uff43\uff44\uff45\uff46\uff47\uff48",
        "\uff10\uff11\uff12\uff13\uff14\uff15\uff16\uff17\uff18\uff19")
    hw <- c("ABCDEFGH", "abcdefgh", "0123456789")
    x <- chartr(paste(fw, collapse=""), paste(hw, collapse=""), x)
    toupper(x)
}

irtc_score_bind_key <- function(resp, key)
{
    key <- unlist(key)
    if (is.null(names(key)) || !any(nzchar(names(key)))) {
        if (length(key) != ncol(resp)) {
            irtc_stop(code="E203",
                en=paste0("Unnamed 'key' has length ", length(key),
                    " but the data has ", ncol(resp), " item columns."),
                zh=paste0("\u672a\u547d\u540d\u7684 'key' \u957f\u5ea6\u4e3a ", length(key),
                    "\uff0c\u4f46\u6570\u636e\u6709 ", ncol(resp), " \u4e2a\u9898\u76ee\u5217\u3002"),
                fix_en=paste0("Use a named key, e.g. c(Q1=\"A\", Q2=\"B\"),",
                    " or match the key length to the item columns."),
                fix_zh=paste0("\u8bf7\u4f7f\u7528\u5e26\u9898\u540d\u7684 key\uff08\u5982 c(Q1=\"A\", ",
                    "Q2=\"B\")\uff09\uff0c\u6216\u8ba9 key \u957f\u5ea6\u4e0e\u9898\u76ee\u5217\u6570\u4e00\u81f4\u3002"),
                class="irtc_error_scoring",
                data=list(key_length=length(key), n_items=ncol(resp)))
        }
        names(key) <- colnames(resp)
    }
    unknown <- setdiff(names(key), colnames(resp))
    if (length(unknown) > 0L) {
        irtc_stop(code="E204",
            en=paste0("Key item(s) not found in the data: ",
                paste(unknown, collapse=", "), "."),
            zh=paste0("\u7b54\u6848\u952e\u4e2d\u7684\u9898\u76ee\u5728\u6570\u636e\u4e2d\u4e0d\u5b58\u5728\uff1a",
                paste(unknown, collapse="\u3001"), "\u3002"),
            fix_en="Check colnames() of your data against names(key).",
            fix_zh="\u8bf7\u6838\u5bf9\u6570\u636e\u5217\u540d colnames() \u4e0e names(key) \u662f\u5426\u4e00\u81f4\u3002",
            class="irtc_error_scoring", data=list(items=unknown))
    }
    key
}

irtc_score_key <- function(resp, key, na_as_wrong=FALSE, partial=NULL)
{
    log <- irtc_log_new()
    ## as.character() inside the normaliser drops names; restore them
    key_norm <- irtc_score_normalize(key)
    names(key_norm) <- names(key)
    if (is.null(partial)) partial <- list()
    n_partial <- 0L
    for (item in names(key)) {
        col <- irtc_score_normalize(resp[[item]])
        col[col %in% c("NA", "")] <- NA_character_
        p_ans <- partial[[item]]
        if (length(p_ans) > 0L) {
            ## partial credit: full answer = 2, partial answer = 1, other 0
            p_norm <- irtc_score_normalize(p_ans)
            scored <- ifelse(is.na(col), NA_real_,
                ifelse(col %in% key_norm[[item]], 2,
                    ifelse(col %in% p_norm, 1, 0)))
            n_partial <- n_partial + 1L
        } else {
            scored <- ifelse(is.na(col), NA_real_,
                as.numeric(col %in% key_norm[[item]]))
        }
        if (na_as_wrong) scored[is.na(scored)] <- 0
        resp[[item]] <- scored
    }
    log <- irtc_log_add(log, "score", "I200",
        en=paste0("Scored ", length(key), " item(s) against the answer key",
            if (na_as_wrong) " (missing responses counted as wrong)" else "",
            "."),
        zh=paste0("\u5df2\u6309\u7b54\u6848\u952e\u5bf9 ", length(key), " \u4e2a\u9898\u76ee\u8ba1\u5206",
            if (na_as_wrong) "\uff08\u7f3a\u5931\u4f5c\u7b54\u6309 0 \u5206\u8ba1\uff09" else "", "\u3002"))
    if (n_partial > 0L) {
        log <- irtc_log_add(log, "score", "I202",
            en=paste0("Applied partial credit to ", n_partial,
                " item(s): full answer = 2, partial answer = 1, other = 0."),
            zh=paste0("\u5bf9 ", n_partial, " \u9053\u9898\u5e94\u7528\u5206\u90e8\u8ba1\u5206\uff1a\u5b8c\u5168\u6b63\u786e = 2 \u5206\uff0c\u90e8\u5206\u6b63\u786e = 1 \u5206\uff0c\u5176\u4f59 = 0 \u5206\u3002"))
    }
    list(resp=resp, log=log, key=key)
}

irtc_score_rules <- function(resp, rules)
{
    log <- irtc_log_new()
    rules <- as.data.frame(rules, stringsAsFactors=FALSE)
    needed <- c("item", "response", "score")
    if (!all(needed %in% colnames(rules))) {
        irtc_stop(code="E205",
            en=paste0("'rules' must have columns: item, response, score."),
            zh="\u8ba1\u5206\u89c4\u5219\u8868 'rules' \u5fc5\u987b\u5305\u542b item\u3001response\u3001score \u4e09\u5217\u3002",
            fix_en=paste0("Example: data.frame(item=\"Q1\", ",
                "response=c(\"A\",\"B\"), score=c(2,1))."),
            fix_zh=paste0("\u793a\u4f8b\uff1adata.frame(item=\"Q1\", ",
                "response=c(\"A\",\"B\"), score=c(2,1))\u3002"),
            class="irtc_error_scoring")
    }
    rules$item <- as.character(rules$item)
    rules$score <- suppressWarnings(as.numeric(as.character(rules$score)))
    if (anyNA(rules$score)) {
        irtc_stop(code="E206",
            en="Column 'score' in 'rules' contains non-numeric values.",
            zh="\u8ba1\u5206\u89c4\u5219\u8868\u7684 score \u5217\u5305\u542b\u975e\u6570\u503c\u3002",
            fix_en="All scores must be numbers (e.g. 0, 1, 2).",
            fix_zh="score \u5217\u5fc5\u987b\u5168\u90e8\u4e3a\u6570\u5b57\uff08\u5982 0\u30011\u30012\uff09\u3002",
            class="irtc_error_scoring")
    }
    unknown <- setdiff(unique(rules$item), colnames(resp))
    if (length(unknown) > 0L) {
        irtc_stop(code="E204",
            en=paste0("Rule item(s) not found in the data: ",
                paste(unknown, collapse=", "), "."),
            zh=paste0("\u8ba1\u5206\u89c4\u5219\u8868\u4e2d\u7684\u9898\u76ee\u5728\u6570\u636e\u4e2d\u4e0d\u5b58\u5728\uff1a",
                paste(unknown, collapse="\u3001"), "\u3002"),
            fix_en="Check colnames() of your data against rules$item.",
            fix_zh="\u8bf7\u6838\u5bf9\u6570\u636e\u5217\u540d colnames() \u4e0e rules$item \u662f\u5426\u4e00\u81f4\u3002",
            class="irtc_error_scoring", data=list(items=unknown))
    }
    unmatched <- character(0)
    for (item in unique(rules$item)) {
        sub <- rules[rules$item == item, , drop=FALSE]
        map_from <- irtc_score_normalize(sub$response)
        col <- irtc_score_normalize(resp[[item]])
        col[col %in% c("NA", "")] <- NA_character_
        idx <- match(col, map_from, incomparables=NA_character_)
        miss <- !is.na(col) & is.na(idx)
        if (any(miss)) {
            unmatched <- c(unmatched, paste0(item, ": ",
                paste(sort(unique(col[miss])), collapse="/")))
        }
        resp[[item]] <- sub$score[idx]
    }
    if (length(unmatched) > 0L) {
        irtc_warn(code="W207",
            en=paste0("Some observed responses had no scoring rule and were",
                " set to NA - ", paste(unmatched, collapse="; "), "."),
            zh=paste0("\u90e8\u5206\u4f5c\u7b54\u6ca1\u6709\u5bf9\u5e94\u7684\u8ba1\u5206\u89c4\u5219\uff0c\u5df2\u8bb0\u4e3a NA \u2014\u2014 ",
                paste(unmatched, collapse="\uff1b"), "\u3002"),
            fix_en="Add rows to 'rules' covering these responses.",
            fix_zh="\u8bf7\u5728 rules \u4e2d\u8865\u5145\u8fd9\u4e9b\u4f5c\u7b54\u7684\u8ba1\u5206\u89c4\u5219\u3002",
            class="irtc_warning_scoring", data=list(unmatched=unmatched))
    }
    log <- irtc_log_add(log, "score", "I201",
        en=paste0("Applied scoring rules to ",
            length(unique(rules$item)), " item(s)."),
        zh=paste0("\u5df2\u6309\u8ba1\u5206\u89c4\u5219\u8868\u5bf9 ", length(unique(rules$item)),
            " \u4e2a\u9898\u76ee\u8ba1\u5206\u3002"))
    list(resp=resp, log=log)
}

## --------------------------------------------------------------------------
## Key / rules file readers
## --------------------------------------------------------------------------

irtc_score_answer_name_pool <- function()
{
    c("answer", "answers", "key", "correct", "correct_answer",
      "correctanswer", "\u7b54\u6848", "\u6b63\u786e\u7b54\u6848", "\u6807\u51c6\u7b54\u6848")
}

irtc_score_partial_name_pool <- function()
{
    c("partial_answer", "partial_answers", "partialanswer", "partial",
      "\u90e8\u5206\u6b63\u786e\u7b54\u6848", "\u90e8\u5206\u7b54\u6848", "\u90e8\u5206\u6b63\u786e")
}

irtc_score_rules_name_map <- function()
{
    c("\u9898\u76ee"="item", "\u9898\u53f7"="item", "\u8bd5\u9898"="item",
      "\u4f5c\u7b54"="response", "\u9009\u9879"="response", "\u56de\u7b54"="response",
      "\u7b54\u6848"="response",
      "\u5206\u503c"="score", "\u5f97\u5206"="score", "\u5206\u6570"="score")
}

## Split a multi-answer cell like "B|C" / "B;C" / "B\u3001C" into a vector.
irtc_score_split_answers <- function(x)
{
    if (is.na(x) || !nzchar(trimws(as.character(x)))) return(character(0))
    parts <- strsplit(as.character(x), "[|;,/\u3001\uff1b\uff0c]")[[1L]]
    parts <- trimws(parts)
    parts[nzchar(parts)]
}

## Read an answer-key table: an item column, an answer column, and an
## optional partial-answer column. Returns list(key=..., partial=...).
irtc_score_read_key <- function(x, sheet=1)
{
    if (!file.exists(x)) {
        irtc_stop(code="E103",
            en=paste0("Answer-key file not found: '", x, "'."),
            zh=paste0("\u627e\u4e0d\u5230\u7b54\u6848\u952e\u6587\u4ef6\uff1a'", x, "'\u3002"),
            fix_en="Check the path and the working directory (getwd()).",
            fix_zh="\u8bf7\u68c0\u67e5\u6587\u4ef6\u8def\u5f84\u548c\u5f53\u524d\u5de5\u4f5c\u76ee\u5f55\uff08getwd()\uff09\u3002",
            class="irtc_error_data_format", data=list(path=x))
    }
    raw <- irtc_read_file(x, sheet=sheet, na_strings=c("", "NA"))
    for (j in seq_along(raw)) {
        if (is.factor(raw[[j]])) raw[[j]] <- as.character(raw[[j]])
        if (is.character(raw[[j]])) raw[[j]] <- trimws(raw[[j]])
    }
    lc <- tolower(trimws(colnames(raw)))
    item_col <- which(lc %in% irtc_q_item_name_pool())
    ans_col <- which(lc %in% irtc_score_answer_name_pool())
    if (length(item_col) == 0L || length(ans_col) == 0L) {
        irtc_stop(code="E207",
            en=paste0("The answer-key file needs an item column ('item', ",
                "\u9898\u76ee, ...) and an answer column ('answer', \u7b54\u6848, ...). ",
                "Found: ", paste(colnames(raw), collapse=", "), "."),
            zh=paste0("\u7b54\u6848\u952e\u6587\u4ef6\u5fc5\u987b\u5305\u542b\u9898\u76ee\u5217\uff08'item'\u3001'\u9898\u76ee' \u7b49\uff09\u548c\u7b54\u6848\u5217\uff08'answer'\u3001'\u7b54\u6848' \u7b49\uff09\u3002\u5b9e\u9645\u5217\u540d\uff1a",
                paste(colnames(raw), collapse="\u3001"), "\u3002"),
            fix_en="Rename the columns and read again.",
            fix_zh="\u8bf7\u4fee\u6539\u5217\u540d\u540e\u91cd\u65b0\u8bfb\u5165\u3002",
            class="irtc_error_scoring",
            data=list(columns=colnames(raw)))
    }
    items <- as.character(raw[[item_col[1L]]])
    if (anyNA(items) || any(!nzchar(items))) {
        irtc_stop(code="E207",
            en="The answer-key item column contains empty values.",
            zh="\u7b54\u6848\u952e\u7684\u9898\u76ee\u5217\u5305\u542b\u7a7a\u503c\u3002",
            fix_en="Every row needs an item name.",
            fix_zh="\u6bcf\u4e00\u884c\u90fd\u5fc5\u987b\u6709\u9898\u76ee\u540d\u3002",
            class="irtc_error_scoring")
    }
    if (anyDuplicated(items) > 0L) {
        dup <- unique(items[duplicated(items)])
        irtc_stop(code="E208",
            en=paste0("Duplicated item(s) in the answer-key file: ",
                paste(dup, collapse=", "), "."),
            zh=paste0("\u7b54\u6848\u952e\u6587\u4ef6\u4e2d\u7684\u9898\u76ee\u91cd\u590d\uff1a",
                paste(dup, collapse="\u3001"), "\u3002"),
            fix_en="Each item may appear only once in a key file.",
            fix_zh="\u7b54\u6848\u952e\u4e2d\u6bcf\u9053\u9898\u53ea\u80fd\u51fa\u73b0\u4e00\u6b21\u3002",
            class="irtc_error_scoring", data=list(items=dup))
    }
    key <- stats::setNames(as.character(raw[[ans_col[1L]]]), items)
    if (anyNA(key) || any(!nzchar(key))) {
        empty <- items[is.na(key) | !nzchar(key)]
        irtc_stop(code="E207",
            en=paste0("Missing answer(s) in the key file for item(s): ",
                paste(empty, collapse=", "), "."),
            zh=paste0("\u7b54\u6848\u952e\u6587\u4ef6\u4e2d\u4ee5\u4e0b\u9898\u76ee\u7f3a\u5c11\u7b54\u6848\uff1a",
                paste(empty, collapse="\u3001"), "\u3002"),
            fix_en="Fill in the answers and read again.",
            fix_zh="\u8bf7\u8865\u5168\u7b54\u6848\u540e\u91cd\u65b0\u8bfb\u5165\u3002",
            class="irtc_error_scoring", data=list(items=empty))
    }
    partial <- stats::setNames(vector("list", length(items)), items)
    p_col <- which(lc %in% irtc_score_partial_name_pool())
    if (length(p_col) > 0L) {
        vals <- raw[[p_col[1L]]]
        for (i in seq_along(items)) {
            partial[[items[i]]] <- irtc_score_split_answers(vals[i])
        }
    }
    list(key=key, partial=partial)
}

## Read a scoring-rules table (item / response / score), accepting the
## common Chinese column names as aliases.
irtc_score_read_rules <- function(x, sheet=1)
{
    if (!file.exists(x)) {
        irtc_stop(code="E103",
            en=paste0("Scoring-rules file not found: '", x, "'."),
            zh=paste0("\u627e\u4e0d\u5230\u8ba1\u5206\u89c4\u5219\u6587\u4ef6\uff1a'", x, "'\u3002"),
            fix_en="Check the path and the working directory (getwd()).",
            fix_zh="\u8bf7\u68c0\u67e5\u6587\u4ef6\u8def\u5f84\u548c\u5f53\u524d\u5de5\u4f5c\u76ee\u5f55\uff08getwd()\uff09\u3002",
            class="irtc_error_data_format", data=list(path=x))
    }
    raw <- irtc_read_file(x, sheet=sheet, na_strings=c("", "NA"))
    map <- irtc_score_rules_name_map()
    nm <- trimws(colnames(raw))
    hit <- nm %in% names(map)
    nm[hit] <- unname(map[nm[hit]])
    colnames(raw) <- nm
    raw
}
