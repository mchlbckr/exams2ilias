make_itembody_ilias <- function(rtiming = FALSE, shuffle = FALSE, rshuffle = shuffle,
  minnumber = NULL, maxnumber = NULL, defaultval = NULL, minvalue = NULL,
  maxvalue = NULL, cutvalue = NULL, enumerate = FALSE, digits = NULL, tolerance = is.null(digits),
  fix_num = FALSE, maxchars = c(32, 1, 12),
  eval = list(partial = TRUE, rule = "false2", negative = FALSE),
  table_strategy = c("html_basic", "pre", "plain", "html_styled", "keep"))
{
  table_strategy <- match.arg(table_strategy)

  function(x) {
    flavor <- "ilias"

    x$question <- ilias_normalize_tables(x$question, table_strategy)

    points <- if(is.null(x$metainfo$points)) 1 else x$metainfo$points

    solution <- if(!is.list(x$metainfo$solution)) {
      list(x$metainfo$solution)
    } else {
      x$metainfo$solution
    }
    n <- length(solution)

    questionlist <- if(!is.list(x$questionlist)) {
      if(x$metainfo$type == "cloze") {
        g <- rep(seq_along(x$metainfo$solution), sapply(x$metainfo$solution, length))
        split(x$questionlist, g)
      } else {
        list(x$questionlist)
      }
    } else {
      x$questionlist
    }
    if(length(questionlist) < 1L) {
      questionlist <- NULL
    } else {
      questionlist <- lapply(questionlist, function(q) {
        ifelse(grepl("<span", q, fixed = TRUE), q, paste0("<span>", q, "</span>"))
      })
    }
    if(is.null(questionlist)) {
      questionlist <- vector("list", n)
    }
    if(length(questionlist) < n) {
      questionlist <- c(questionlist, vector("list", n - length(questionlist)))
    }

    tol <- if(!is.list(x$metainfo$tolerance)) {
      if(x$metainfo$type == "cloze") as.list(x$metainfo$tolerance) else list(x$metainfo$tolerance)
    } else {
      x$metainfo$tolerance
    }
    tol <- rep(tol, length.out = n)

    if(length(points) == 1L && x$metainfo$type == "cloze") points <- points / n

    q_points <- rep(points, length.out = n)
    if(x$metainfo$type == "cloze") points <- sum(q_points)

    type <- x$metainfo$type
    type <- if(type == "cloze") x$metainfo$clozetype else rep(type, length.out = n)

    if(is.null(eval) || length(eval) < 1L) eval <- exams_eval()
    if(!is.list(eval)) stop("'eval' needs to specify a list of partial/negative/rule")
    eval <- eval[match(c("partial", "negative", "rule"), names(eval), nomatch = 0)]
    if(x$metainfo$type %in% c("num", "string", "schoice")) eval$partial <- FALSE
    eval <- do.call(exams_eval, eval)

    maxchars <- if(is.null(x$metainfo$maxchars)) {
      if(length(maxchars) < 2L) c(maxchars, NA, NA) else maxchars[1:3]
    } else {
      x$metainfo$maxchars
    }
    if(!is.list(maxchars)) maxchars <- list(maxchars)
    maxchars <- rep(maxchars, length.out = n)
    for(j in seq_along(maxchars)) {
      if(length(maxchars[[j]]) < 2L) maxchars[[j]] <- c(maxchars[[j]], NA, NA)
    }

    xml <- c(
      '<presentation>',
      '<flow>',
      if(!is.null(x$question)) {
        c(
          '<material>',
          '<matbreak/>',
          '<mattext texttype="text/html" charset="utf-8"><![CDATA[',
          x$question,
          ']]></mattext>',
          '<matbreak/>',
          '</material>'
        )
      } else {
        NULL
      }
    )

    letters2 <- c(letters, paste0(sort(rep(letters, length(letters))), rep(letters, length(letters))))

    ids <- pv <- vector("list", n)
    for(i in seq_len(n)) {
      iid <- x$metainfo$id

      ids[[i]] <- list(
        response = paste(iid, "RESPONSE", ilias_make_id(7), sep = "_"),
        questions = paste(iid, ilias_make_id(10, length(solution[[i]])), sep = "_")
      )

      if(type[i] %in% c("schoice", "mchoice")) {
        pv[[i]] <- eval$pointvec(solution[[i]])
      } else {
        pv[[i]] <- eval$pointvec(TRUE)
      }
      pv[[i]]["pos"] <- pv[[i]]["pos"] * q_points[i]
      if(grepl("choice", type[i])) pv[[i]]["neg"] <- pv[[i]]["neg"] * q_points[i]

      txml <- character(0)

      if(grepl("choice", type[i])) {
        choice_labels <- questionlist[[i]]
        if(length(choice_labels) < length(solution[[i]])) {
          choice_labels <- c(choice_labels, rep("", length(solution[[i]]) - length(choice_labels)))
        }

        txml <- c(
          paste(
            '<response_lid ident="', ids[[i]]$response, '" rcardinality="',
            if(type[i] == "mchoice") "Multiple" else "Single",
            '" rtiming=', if(rtiming) '"Yes"' else '"No"', '>',
            sep = ""
          ),
          paste('<render_choice shuffle="', if(shuffle) "Yes" else "No", '">', sep = "")
        )

        for(j in seq_along(solution[[i]])) {
          choice_text <- choice_labels[j]
          if(is.na(choice_text)) choice_text <- ""
          txml <- c(
            txml,
            '<flow_label class="List">',
            paste(
              '<response_label ident="', ids[[i]]$questions[j], '" rshuffle="',
              if(rshuffle) "Yes" else "No", '">',
              sep = ""
            ),
            '<material>',
            '<mattext texttype="text/html" charset="utf-8"><![CDATA[',
            paste(
              if(enumerate && n > 1L) {
                paste(
                  letters2[if(x$metainfo$type == "cloze") i else j], ".",
                  if(x$metainfo$type == "cloze" && length(solution[[i]]) > 1L) paste0(j, ".") else NULL,
                  sep = ""
                )
              } else {
                NULL
              },
              choice_text
            ),
            ']]></mattext>',
            '</material>',
            '</response_label>',
            '</flow_label>'
          )
        }

        txml <- c(txml, '</render_choice>', '</response_lid>')
      }

      if(type[i] %in% c("string", "num")) {
        for(j in seq_along(solution[[i]])) {
          soltext <- if(type[i] == "num") {
            if(!is.null(digits)) format(round(solution[[i]][j], digits), nsmall = digits) else solution[[i]][j]
          } else {
            if(!is.character(solution[[i]][j])) format(solution[[i]][j]) else solution[[i]][j]
          }

          qtxt <- if(length(questionlist[[i]]) >= j) questionlist[[i]][j] else NA_character_
          qtxt <- ilias_normalize_tables(qtxt, table_strategy)
          qlc <- .empty_text(qtxt)

          txml <- c(
            txml,
            if(!qlc) {
              c(
                '<material>',
                paste(
                  '<mattext><![CDATA[',
                  paste(if(enumerate && n > 1L) paste0(letters2[i], ".") else NULL, qtxt),
                  ']]></mattext>',
                  sep = ""
                ),
                '</material>',
                '<material>', '<matbreak/>', '</material>'
              )
            } else {
              NULL
            },
            paste(
              if(type[i] == "string" || !tolerance || fix_num) '<response_str ident="' else '<response_num ident="',
              ids[[i]]$response,
              if(!is.na(maxchars[[i]][3])) '" rcardinality="Ordered"' else '" rcardinality="Single"',
              if(type[i] == "num" && tolerance && !fix_num) ' numtype="Decimal"' else NULL,
              '>',
              sep = ""
            ),
            paste(
              '<render_fib',
              if(type[i] == "num" && tolerance && !fix_num) ' fibtype="Decimal"' else NULL,
              if(!is.na(maxchars[[i]][1])) paste0(' maxchars="', max(c(nchar(soltext), maxchars[[i]][1])), '"') else NULL,
              if(!is.na(maxchars[[i]][2])) paste0(' rows="', maxchars[[i]][2], '"') else NULL,
              if(!is.na(maxchars[[i]][3])) paste0(' columns="', maxchars[[i]][3], '"') else NULL,
              if(!is.na(maxchars[[i]][3]) && (type[i] == "string" || !tolerance || fix_num)) ' fibtype="String"' else NULL,
              if(!is.na(maxchars[[i]][3])) ' prompt="Box"' else NULL,
              '>',
              sep = ""
            ),
            '<flow_label class="Block">',
            paste0('<response_label ident="', ids[[i]]$response, '" rshuffle="No"/>'),
            '</flow_label>',
            '</render_fib>',
            if(type[i] == "string" || !tolerance || fix_num) '</response_str>' else '</response_num>',
            '<material>', '<matbreak/>', '</material>'
          )
        }
      }

      xml <- c(xml, txml)
    }

    xml <- c(xml, '</flow>', '</presentation>')

    if(is.null(minvalue)) {
      if(eval$negative) {
        minvalue <- sum(sapply(pv, function(x) x["neg"]))
      } else {
        minvalue <- 0
      }
    }

    xml <- c(
      xml,
      '<resprocessing>',
      '<outcomes>',
      paste(
        '<decvar varname="SCORE" vartype="Decimal" defaultval="',
        if(is.null(defaultval)) 0 else defaultval,
        '" minvalue="', if(is.null(minvalue) || is.na(minvalue)) 0 else minvalue,
        '" maxvalue="', if(is.null(maxvalue)) points else maxvalue,
        '" cutvalue="', if(is.null(cutvalue)) points else cutvalue,
        '"/>',
        sep = ""
      ),
      '</outcomes>'
    )

    if(x$metainfo$type == "num") {
      # ILIAS takes the last setvar as the question's point value.
      value <- solution[[1L]]
      if(!tolerance && !is.null(digits)) value <- round(value, digits)
      delta <- if(tolerance) max(tol[[1L]], 0) else 0
      bounds <- format(c(value - delta, value + delta), digits = 15L, scientific = FALSE,
        trim = TRUE, decimal.mark = ".")
      response <- ids[[1L]]$response
      xml <- c(xml,
        '<respcondition>',
        '<conditionvar>',
        paste0('<vargte respident="', response, '">', bounds[1L], '</vargte>'),
        paste0('<varlte respident="', response, '">', bounds[2L], '</varlte>'),
        '</conditionvar>',
        paste0('<setvar varname="SCORE" action="Add">', points, '</setvar>'),
        '<displayfeedback feedbacktype="Response" linkrefid="Mastery"/>',
        '</respcondition>',
        '<respcondition title="Fail" continue="Yes">',
        '<conditionvar><other/></conditionvar>',
        '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
        '</respcondition>',
        '</resprocessing>'
      )
      attr(xml, "enumerate") <- enumerate
      return(xml)
    }

    correct_answers <- wrong_answers <- correct_num <- wrong_num <- vector("list", n)
    for(i in seq_len(n)) {
      if(grepl("choice", type[i])) {
        for(j in seq_along(solution[[i]])) {
          if(solution[[i]][j]) {
            correct_answers[[i]] <- c(
              correct_answers[[i]],
              paste(
                '<varequal respident="', ids[[i]]$response, '" case="Yes">',
                ids[[i]]$questions[j], '</varequal>',
                sep = ""
              )
            )
          } else {
            wrong_answers[[i]] <- c(
              wrong_answers[[i]],
              paste(
                '<varequal respident="', ids[[i]]$response, '" case="Yes">',
                ids[[i]]$questions[j], '</varequal>',
                sep = ""
              )
            )
          }
        }
      }

      if(type[i] %in% c("string", "num")) {
        for(j in seq_along(solution[[i]])) {
          if(type[i] == "string") {
            soltext <- if(!is.character(solution[[i]][j])) {
              format(round(solution[[i]][j], digits), nsmall = digits)
            } else {
              solution[[i]][j]
            }
            correct_answers[[i]] <- c(
              correct_answers[[i]],
              paste('<varequal respident="', ids[[i]]$response, '" case="No"><![CDATA[', soltext, ']]></varequal>', sep = "")
            )
          } else {
            correct_answers[[i]] <- c(
              correct_answers[[i]],
              if(!tolerance) {
                paste(
                  '<varequal respident="', ids[[i]]$response, '" case="No"><![CDATA[',
                  if(!is.null(digits)) format(round(solution[[i]][j], digits), nsmall = digits) else solution[[i]][j],
                  ']]></varequal>',
                  sep = ""
                )
              } else {
                if(fix_num) {
                  correct_num[[i]] <- c(
                    correct_num[[i]],
                    paste(
                      '<varequal respident="', ids[[i]]$response, '" case="No"><![CDATA[',
                      if(!is.null(digits)) format(round(solution[[i]][j], digits), nsmall = digits) else solution[[i]][j],
                      ']]></varequal>',
                      sep = ""
                    )
                  )
                }
                wrong_num[[i]] <- paste(
                  '<and>',
                  paste0('<vargte respident="', ids[[i]]$response, '">', solution[[i]][j] - max(tol[[i]]), '</vargte>'),
                  paste0('<varlte respident="', ids[[i]]$response, '">', solution[[i]][j] + max(tol[[i]]), '</varlte>'),
                  '</and>',
                  sep = "\n"
                )
              }
            )
          }
        }
      }

      if(!is.null(correct_answers[[i]])) {
        attr(correct_answers[[i]], "points") <- pv[[i]]
        attr(correct_answers[[i]], "type") <- type[i]
      }
      if(!is.null(wrong_answers[[i]])) attr(wrong_answers[[i]], "points") <- pv[[i]]
    }

    correct_answers <- ilias_delete_NULLs(correct_answers)
    wrong_answers <- ilias_delete_NULLs(wrong_answers)
    correct_num <- unlist(ilias_delete_NULLs(correct_num))
    wrong_num <- ilias_delete_NULLs(wrong_num)
    if(length(wrong_num)) {
      wrong_num <- unlist(sapply(wrong_num, function(x) paste('<not>', x, '</not>', collapse = '\n')))
    }

    if(x$metainfo$type == "schoice") {
      xml <- c(
        xml,
        '<respcondition title="Mastery" continue="Yes">',
        '<conditionvar>',
        unlist(correct_answers),
        '</conditionvar>',
        paste('<setvar varname="SCORE" action="Add">', points, '</setvar>', sep = ""),
        '<displayfeedback feedbacktype="Response" linkrefid="Mastery"/>',
        '</respcondition>',
        '<respcondition title="Fail" continue="Yes">',
        '<conditionvar><other/></conditionvar>',
        '<setvar varname="SCORE" action="Set">0</setvar>',
        '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
        '</respcondition>'
      )
    } else if(x$metainfo$type == "mchoice") {
      if(length(correct_answers)) {
        for(i in seq_along(correct_answers)) {
          for(j in correct_answers[[i]]) {
            pts <- if(eval$partial) attr(correct_answers[[i]], "points")["pos"] else points
            xml <- c(
              xml,
              '<respcondition continue="Yes">',
              '<conditionvar>', j, '</conditionvar>',
              paste0('<setvar varname="SCORE" action="Add">', pts, '</setvar>'),
              '</respcondition>',
              '<respcondition continue="Yes">',
              '<conditionvar><not>', j, '</not></conditionvar>',
              '<setvar varname="SCORE" action="Add">0</setvar>',
              '</respcondition>'
            )
          }
        }
      }
      if(length(wrong_answers)) {
        for(i in seq_along(wrong_answers)) {
          for(j in wrong_answers[[i]]) {
            pts <- if(eval$partial) attr(wrong_answers[[i]], "points")["neg"] else 0
            xml <- c(
              xml,
              '<respcondition continue="Yes">',
              '<conditionvar>', j, '</conditionvar>',
              paste0('<setvar varname="SCORE" action="Add">', pts, '</setvar>'),
              '</respcondition>',
              '<respcondition continue="Yes">',
              '<conditionvar><not>', j, '</not></conditionvar>',
              '<setvar varname="SCORE" action="Add">0</setvar>',
              '</respcondition>'
            )
          }
        }
      }
      xml <- c(
        xml,
        '<respcondition title="Fail" continue="Yes">',
        '<conditionvar><other/></conditionvar>',
        '<setvar varname="SCORE" action="Set">0</setvar>',
        '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
        '</respcondition>'
      )
    } else {
      if((eval$partial || x$metainfo$type == "cloze")) {
        if(length(correct_answers)) {
          for(i in seq_along(correct_answers)) {
            for(j in correct_answers[[i]]) {
              xml <- c(
                xml,
                '<respcondition continue="Yes" title="Mastery">',
                '<conditionvar>', j, '</conditionvar>',
                paste('<setvar varname="SCORE" action="Add">', attr(correct_answers[[i]], "points")["pos"], '</setvar>', sep = ""),
                '</respcondition>'
              )
            }
          }
        }
        if(length(wrong_answers)) {
          for(i in seq_along(wrong_answers)) {
            for(j in wrong_answers[[i]]) {
              xml <- c(
                xml,
                '<respcondition continue="Yes" title="Fail">',
                '<conditionvar>', j, '</conditionvar>',
                paste('<setvar varname="SCORE" action="Add">', attr(wrong_answers[[i]], "points")["neg"], '</setvar>', sep = ""),
                '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
                '</respcondition>'
              )
            }
          }
        }
      }

      if(eval$partial && x$metainfo$type == "cloze" && length(correct_answers)) {
        for(i in seq_along(correct_answers)) {
          ctype <- attr(correct_answers[[i]], "type")
          if(ctype %in% c("string", "num", "schoice")) {
            xml <- c(
              xml,
              '<respcondition title="Fail" continue="Yes">',
              '<conditionvar>', '<not>', correct_answers[[i]], '</not>', '</conditionvar>',
              paste('<setvar varname="SCORE" action="Add">', attr(correct_answers[[i]], "points")["neg"], '</setvar>', sep = ""),
              '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
              '</respcondition>'
            )
          }
        }
      }

      xml <- c(
        xml,
        '<respcondition title="Mastery" continue="Yes">',
        '<conditionvar>',
        if(length(correct_answers) > 1L || grepl("choice", x$metainfo$type)) '<and>' else NULL,
        unlist(correct_answers),
        if(length(correct_answers) > 1L || grepl("choice", x$metainfo$type)) '</and>' else NULL,
        if(length(wrong_answers)) c('<not>', '<or>', unlist(wrong_answers), '</or>', '</not>') else NULL,
        '</conditionvar>',
        if(!eval$partial) paste('<setvar varname="SCORE" action="Set">', points, '</setvar>', sep = "") else NULL,
        '<displayfeedback feedbacktype="Response" linkrefid="Mastery"/>',
        '</respcondition>'
      )

      if(length(correct_num)) {
        for(j in correct_num) {
          xml <- c(
            xml,
            '<respcondition continue="Yes" title="Mastery">',
            '<conditionvar>', j, '</conditionvar>',
            if(fix_num) {
              c(
                paste('<setvar varname="SCORE" action="Add">', 0.001, '</setvar>', sep = ""),
                paste('<setvar varname="SCORE" action="Add">', -0.001, '</setvar>', sep = "")
              )
            } else {
              NULL
            },
            '</respcondition>'
          )
        }
      }

      if(length(correct_answers)) {
        for(j in seq_along(correct_answers)) {
          if(attr(correct_answers[[j]], "type") != "num") {
            xml <- c(
              xml,
              '<respcondition continue="Yes" title="Mastery">',
              '<conditionvar>', correct_answers[[j]], '</conditionvar>',
              '</respcondition>'
            )
          }
        }
      }

      correct_answers <- unlist(correct_answers)
      wrong_answers <- c(unlist(wrong_answers), unlist(wrong_num))

      if(!eval$partial && x$metainfo$type == "cloze") {
        if(length(correct_answers)) {
          for(i in seq_along(correct_answers)) {
            xml <- c(
              xml,
              '<respcondition title="Fail" continue="Yes">',
              '<conditionvar>', '<not>', correct_answers[[i]], '</not>', '</conditionvar>',
              paste('<setvar varname="SCORE" action="Add">', -1 * n * points, '</setvar>', sep = ""),
              '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
              '</respcondition>'
            )
          }
        }

        if(length(wrong_answers)) {
          for(i in seq_along(wrong_answers)) {
            xml <- c(
              xml,
              '<respcondition continue="Yes" title="Fail">',
              '<conditionvar>', wrong_answers[[i]], '</conditionvar>',
              paste('<setvar varname="SCORE" action="Add">', -1 * n * points, '</setvar>', sep = ""),
              '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
              '</respcondition>'
            )
          }
        }
      }

      xml <- c(
        xml,
        '<respcondition title="Fail" continue="Yes">',
        '<conditionvar>',
        if(length(wrong_answers)) NULL else '<not>',
        if(length(wrong_answers)) c('<or>', wrong_answers, '</or>') else c(if(length(correct_answers) > 1L) '<and>' else NULL, correct_answers, if(length(correct_answers) > 1L) '</and>' else NULL),
        if(length(wrong_answers)) NULL else '</not>',
        '</conditionvar>',
        if(!eval$partial && !is.na(minvalue)) paste('<setvar varname="SCORE" action="Set">', minvalue, '</setvar>', sep = "") else NULL,
        '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
        '</respcondition>',
        '<respcondition title="Fail" continue="Yes">',
        '<conditionvar>', '<other/>', '</conditionvar>',
        '<setvar varname="SCORE" action="Set">0</setvar>',
        '<displayfeedback feedbacktype="Solution" linkrefid="Solution"/>',
        '</respcondition>'
      )
    }

    xml <- c(xml, '</resprocessing>')
    attr(xml, "enumerate") <- enumerate
    xml
  }
}
