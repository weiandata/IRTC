# IRTC
# Copyright (C) 2026 WEIAN DATA TECH (Beijing) Co., Ltd.
# SPDX-License-Identifier: GPL-2.0-or-later
# See inst/COPYRIGHTS for licensing details.

## File Name: irtc_results.R
## Part of the IRTC package
## Machine-readable results with a stable, documented schema, aimed at
## automated callers (pipelines, AI agents). Column names are fixed English
## snake_case identifiers and never depend on the language option.
## Schema version: irtc_results_schema_version.

irtc_results_schema_version <- "1.2"

irtc_results <- function(mod, resp=NULL, weights=NULL)
{
    if (!inherits(mod, "irtc")) {
        irtc_stop(code="E401",
            en="'mod' must be an irtc model object (from irtc() or irtc.mml).",
            zh="\u53c2\u6570 'mod' \u5fc5\u987b\u662f irtc \u6a21\u578b\u5bf9\u8c61\uff08\u7531 irtc() \u6216 irtc.mml \u4ea7\u751f\uff09\u3002",
            fix_en="Fit a model first, e.g. mod <- irtc(data, model=\"1PL\").",
            fix_zh="\u8bf7\u5148\u4f30\u8ba1\u6a21\u578b\uff0c\u4f8b\u5982 mod <- irtc(data, model=\"1PL\")\u3002",
            class="irtc_error_input")
    }
    ## Validate overrides before any optional extraction can catch errors.
    reuse <- is.null(resp) && is.null(weights)
    if (!is.null(resp)) {
        resp <- irtc_validate_response_order(mod, resp)
    } else {
        resp <- mod$resp
    }
    if (is.null(weights)) weights <- mod$pweights
    pw <- irtc_prep_case_weights(weights, nrow(mod$person))
    if (!reuse && is.null(resp)) {
        irtc_stop(code="E402",
            en="Reweighting item statistics requires response data.",
            zh="\u91cd\u65b0\u52a0\u6743\u9898\u76ee\u7edf\u8ba1\u91cf\u9700\u8981\u4f5c\u7b54\u6570\u636e\u3002",
            fix_en="Pass the fitted responses via resp.",
            fix_zh="\u8bf7\u901a\u8fc7 resp \u4f20\u5165\u62df\u5408\u65f6\u4f7f\u7528\u7684\u4f5c\u7b54\u6570\u636e\u3002",
            class="irtc_error_input")
    }

    ## --- model_info (one row) ------------------------------------------------
    rel <- suppressWarnings(mean(unlist(mod$EAP.rel), na.rm=TRUE))
    if (!is.finite(rel)) rel <- NA_real_
    u <- mod$usability
    si <- u$score_info
    model_info <- data.frame(
        schema_version=irtc_results_schema_version,
        package_version=as.character(utils::packageVersion("IRTC")),
        fit_version=if (is.null(u$package_version)) NA_character_ else u$package_version,
        scoring_version=if (is.null(si$scoring_version)) NA_character_ else si$scoring_version,
        scoring_revision=if (is.null(si$scoring_revision)) NA_integer_ else si$scoring_revision,
        model=if (!is.null(mod$usability$model)) mod$usability$model else
            mod$irtmodel,
        n_persons=mod$nstud,
        n_items=mod$nitems,
        n_dimensions=mod$ndim,
        deviance=round(mod$deviance, 4),
        n_parameters=mod$ic$Npars,
        aic=round(mod$ic$AIC, 4),
        bic=round(mod$ic$BIC, 4),
        eap_reliability=round(rel, 4),
        iterations=mod$iter,
        stringsAsFactors=FALSE
    )
    ## Keep the table flat. Preserve exact item identities for RDS audits
    ## even if only a subset was scored or the analyst used quoted names.
    attr(model_info, "scored_items") <- si$scored_items
    attr(model_info, "recode_map") <- u$recode_map
    dim_names_info <- irtc_dim_names(mod, mod$ndim)
    if (!is.null(dim_names_info)) {
        model_info$dimension_names <- paste(dim_names_info, collapse="|")
    }

    ## --- items ---------------------------------------------------------------
    items <- tryCatch(irtc_param_table(mod, resp=resp, weights=weights),
        error=function(e) NULL)
    if (!is.null(items)) {
        items$schema_version <- NULL
        items$analysis_id <- NULL
        quality <- if (reuse) mod$usability$quality else NULL
        if (is.null(quality) && !is.null(resp)) {
            quality <- tryCatch(irtc_quality(mod, resp=resp, weights=weights),
                error=function(e) NULL)
        }
        if (!is.null(quality)) {
            extra <- data.frame(
                item_id=quality$item,
                discr_ctt=quality$discr,
                outfit=quality$outfit,
                infit=quality$infit,
                rating=quality$rating,
                reasons_en=quality$reasons_en,
                reasons_zh=quality$reasons_zh,
                advice_en=quality$advice_en,
                advice_zh=quality$advice_zh,
                stringsAsFactors=FALSE
            )
            item_order <- items$item_id
            items <- merge(items, extra, by="item_id", all.x=TRUE,
                sort=FALSE)
            items <- items[match(item_order, items$item_id), , drop=FALSE]
            rownames(items) <- NULL
        }
        items$status <- "estimated"
    }

    ## items declared in the Q matrix but removed before estimation
    ## (nobody answered / zero variance) keep an annotated row so the
    ## Q-matrix item set never silently disappears from the output
    if (!is.null(items)) {
        removed <- mod$usability$removed_items
        q_only <- mod$usability$q_only_items
        ## removed = dropped before estimation (no responses / zero
        ## variance); q_only = declared in the Q matrix but absent from
        ## the data. Both keep an annotated row so the declared item set
        ## never silently disappears.
        extra_items <- setdiff(c(removed, q_only), items$item_id)
        extra_items <- extra_items[nzchar(extra_items)]
        if (length(extra_items) > 0L) {
            filler <- items[rep(NA_integer_, length(extra_items)), ,
                drop=FALSE]
            filler$item_id <- extra_items
            filler$status <- ifelse(extra_items %in% removed,
                "dropped_no_response", "declared_not_estimated")
            ## Keep the historical status value for downstream consumers.
            items$drop_reason <- NA_character_
            filler$drop_reason <- ifelse(extra_items %in% mod$usability$zero_variance_items,
                "zero_variance", ifelse(extra_items %in% removed,
                    "no_response", "absent_from_data"))
            items <- rbind(items, filler)
            rownames(items) <- NULL
        }
    }

    ## --- persons ----------------------------------------------------------------
    ## Norm-referenced columns (percentile, T score) are computed on the
    ## weighted sample, so they describe the population the weights represent
    ## rather than the achieved sample.
    persons <- tryCatch({
        eap <- irtc_extract_eap(mod)
        n_dim <- ncol(eap)
        pid <- if (!is.null(mod$pid)) mod$pid else seq_len(nrow(eap))
        p <- data.frame(person_id=irtc_format_id(pid),
            stringsAsFactors=FALSE)
        if (!is.null(resp)) p$n_answered <- rowSums(!is.na(resp))
        if (!is.null(mod$person$score)) p$raw_score <- mod$person$score
        if (!is.null(mod$person$max)) p$max_score <- mod$person$max
        dim_names <- irtc_dim_names(mod, n_dim)
        sd_cols <- grep("^SD\\.EAP", colnames(mod$person), value=TRUE)
        for (d in seq_len(n_dim)) {
            sfx <- if (!is.null(dim_names)) paste0("_", dim_names[d])
                else if (n_dim > 1L) paste0("_dim", d) else ""
            v <- eap[, d]
            p[[paste0("eap", sfx)]] <- round(v, 4)
            if (length(sd_cols) >= d) {
                p[[paste0("se", sfx)]] <- round(mod$person[[sd_cols[d]]], 4)
            }
            p[[paste0("percentile", sfx)]] <-
                round(irtc_weighted_percentile(v, pw), 1)
            p[[paste0("t_score", sfx)]] <-
                round(irtc_weighted_tscore(v, pw), 1)
        }
        p
    }, error=function(e) NULL)

    out <- list(
        model_info=model_info,
        items=items,
        persons=persons,
        cleaning_log=mod$usability$data_log,
        check_issues=if (!is.null(mod$usability$check))
            mod$usability$check$issues else NULL
    )
    class(out) <- "irtc_results"
    out
}

irtc_validate_response_order <- function(mod, resp)
{
    expected <- colnames(mod$resp)
    if (is.null(expected)) expected <- as.character(mod$item$item)
    rows <- rownames(mod$resp)
    if (length(dim(resp)) != 2L || nrow(resp) != nrow(mod$person) ||
        ncol(resp) != mod$nitems ||
        (length(expected) && !is.null(colnames(resp)) &&
            !identical(colnames(resp), expected)) ||
        (!is.null(rows) && !is.null(rownames(resp)) &&
            !identical(rownames(resp), rows))) {
        irtc_stop(code="E403",
            en="Response dimensions or labels do not match the fitted model.",
            zh="\u4f5c\u7b54\u6570\u636e\u7684\u7ef4\u5ea6\u6216\u6807\u7b7e\u4e0e\u62df\u5408\u6a21\u578b\u4e0d\u4e00\u81f4\u3002",
            fix_en="Use the fitted person and item order, after cleaning.",
            fix_zh="\u8bf7\u4f7f\u7528\u6e05\u6d17\u540e\u53c2\u4e0e\u62df\u5408\u7684\u53d7\u8bd5\u8005\u548c\u9898\u76ee\u987a\u5e8f\u3002",
            class="irtc_error_input")
    }
    if (is.null(colnames(resp)) && length(expected)) colnames(resp) <- expected
    resp
}

print.irtc_results <- function(x, lang=irtc_lang(), ...)
{
    cat(irtc_tr("IRTC machine-readable results (schema v",
        "IRTC \u673a\u5668\u53ef\u8bfb\u7ed3\u679c\uff08\u7ed3\u6784\u7248\u672c v", lang),
        irtc_results_schema_version, ")\n", sep="")
    for (name in names(x)) {
        if (is.null(x[[name]])) next
        cat("  $", name, ": ", nrow(x[[name]]), " x ", ncol(x[[name]]),
            "\n", sep="")
    }
    invisible(x)
}

## JSON export (requires the optional 'jsonlite' package).
irtc_json <- function(mod, file=NULL, resp=NULL, pretty=TRUE)
{
    irtc_require("jsonlite",
        purpose_en="export JSON results",
        purpose_zh="\u5bfc\u51fa JSON \u7ed3\u679c")
    results <- if (inherits(mod, "irtc_results")) mod else
        irtc_results(mod, resp=resp)
    json <- jsonlite::toJSON(unclass(results), dataframe="rows",
        na="null", pretty=pretty, auto_unbox=TRUE)
    if (!is.null(file)) {
        con <- base::file(file, open="w", encoding="UTF-8")
        on.exit(close(con))
        writeLines(json, con)
        return(invisible(file))
    }
    json
}
