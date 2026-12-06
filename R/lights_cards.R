# R/lights_cards.R: the warning-light cards, shared by primary_warning_lights.qmd and
# primary_summary.qmd so the two pages draw the same card.
# make_light_cards(W) takes data/primary_warning_lights.rds (R/39) and returns:
#   card(id, full): the card for school cid `id` as an htmltools tag (full = with every lever),
#   css: the cards' style block, to include once per page,
#   now, nl, L, lv, COL, n_now: the prepared tables the cards are drawn from.
make_light_cards <- function(W) {
  suppressPackageStartupMessages({ library(data.table); library(htmltools) })
  L <- as.data.table(W$lights); now <- as.data.table(W$now)[order(-score)]
  nl <- copy(as.data.table(W$now_lights)); lv <- as.data.table(W$levers)
  COL <- c(green = "#2e9e5b", amber = "#f0a202", red = "#d7263d", none = "#c8c8c8")
  n_now <- nrow(now)
  ordn <- function(n) paste0(n, ifelse(n %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[n %% 10 + 1]))
  fmt_val <- function(var, v) {
    f <- L$fmt[match(var, L$var)]
    vapply(seq_along(v), function(i) if (var[i] %in% c("income_pp", "income_pp_adj")) sprintf(f[i], prettyNum(round(v[i], -1), big.mark = ","))
           else sprintf(f[i], v[i]), "")
  }
  nl[, txt := fmt_val(var, value)]
  nl[var == "ofs_score", `:=`(txt = c("Good or better", "Below good", "Serious concern")[value + 1],
                             band_text = sub(" \\(grade at 31 Aug\\)", " (year-end grade)", ofs_text))]
  nl[, ord := match(var, L$var)]
  card <- function(id, full = FALSE) {
    s <- now[cid == id]; li <- nl[cid == id]
    li <- merge(L[, .(var, short, label, weight)], li[, .(var, light, txt, band_text, obs_year)], by = "var", all.x = TRUE)[order(-weight)]
    li[is.na(light), light := "none"]
    band <- div(class = "tt-band", lapply(seq_len(nrow(li)), function(i)
      div(style = sprintf("flex-grow:%.3f;background:%s;", li$weight[i], COL[[li$light[i]]]), li$short[i])))
    rows <- lapply(seq_len(nrow(li)), function(i) tags$tr(
      tags$td(span(class = "dot", style = sprintf("background:%s", COL[[li$light[i]]]))),
      tags$td(li$label[i]),
      tags$td(class = "v", if (li$light[i] == "none") "no data" else li$txt[i]),
      tags$td(class = "b", li$band_text[i], if (!is.na(li$obs_year[i])) span(class = "yr", li$obs_year[i]))))
    l <- lv[cid == id]
    dial <- if (s$overall == "green") div(class = "tt-dial", "In the green: no light is far enough off to lift the score above 15.") else {
      tgt <- if (s$overall == "red") "amber" else "green"
      path <- l[on_path == TRUE]
      lab <- L$short[match(path$var, L$var)]
      summary <- sprintf("To %s: %s (score %d → %d).", tgt, paste(L$label[match(path$var, L$var)], collapse = " + "),
                         round(s$score), round(min(path$after)))
      if (s$overall == "red") summary <- paste(summary, sprintf("To green: %d lights.", s$n_to_green))
      div(class = "tt-dial",
          div(class = "ds", summary),
          if (full) tags$ul(lapply(seq_len(nrow(l)), function(i)
            tags$li(class = if (l$on_path[i]) "on" else NULL,
                    span(class = "pts", sprintf("%s−%.0f", if (l$on_path[i]) "▶ " else "", l$points[i])), " ", l$action[i]))))
    }
    div(class = paste("tt-card", if (full) "full"),
        div(class = "tt-head", style = sprintf("background:%s", COL[[s$overall]]),
            div(class = "nm", s$name),
            div(class = "sc", span(class = "big", round(s$score)), span("/100")),
            div(class = "rk", sprintf("%s of %d in the city", ordn(s$rank), n_now))),
        band,
        tags$table(class = "tt-tab", rows),
        dial,
        div(class = "tt-foot", sprintf("%s pupils%s · %d red, %d amber", prettyNum(round(s$pupils), big.mark = ","),
                                      if (isTRUE(s$academy)) " · academy" else "", s$n_red, s$n_amber)))
  }
  css <- HTML(paste(c("<style>",
    ".tt-card{width:330px;border-radius:10px;overflow:hidden;box-shadow:0 2px 8px rgba(0,0,0,.25);background:#fff;font-size:12px;line-height:1.3;color:#222;display:inline-block;margin:6px;vertical-align:top;white-space:normal}",
    ".tt-card.full{width:360px}",
    ".tt-head{color:#fff;padding:8px 10px;display:grid;grid-template-columns:1fr auto;grid-template-areas:\"nm sc\" \"rk sc\"}",
    ".tt-head .nm{grid-area:nm;font-weight:700;font-size:14px}",
    ".tt-head .rk{grid-area:rk;opacity:.9}",
    ".tt-head .sc{grid-area:sc;text-align:right;align-self:center}",
    ".tt-head .big{font-size:26px;font-weight:800}",
    ".tt-band{display:flex;height:22px;margin:6px 8px;gap:2px}",
    ".tt-band div{color:#fff;font-size:9px;text-align:center;overflow:hidden;line-height:22px;border-radius:3px;min-width:0}",
    ".tt-band.key{height:30px;margin:0 0 8px 0}",
    ".tt-band.key div{line-height:30px;font-size:11px}",
    ".tt-tab{width:calc(100% - 16px);margin:0 8px 4px 8px;border-collapse:collapse;font-size:12px}",
    ".tt-tab td{padding:2px 3px;border-top:1px solid #eee;vertical-align:middle}",
    ".tt-tab td.v{text-align:right;white-space:nowrap}",
    ".tt-tab td.b{color:#666;font-size:10px}",
    ".tt-tab .yr{color:#aaa;margin-left:4px}",
    ".dot{display:inline-block;width:11px;height:11px;border-radius:50%}",
    ".tt-dial{margin:2px 8px 4px;padding:6px 8px;background:#f4f2fb;border-radius:6px;font-size:11px}",
    ".tt-dial .ds{font-weight:600}",
    ".tt-dial ul{margin:4px 0 0 0;padding-left:0;list-style:none}",
    ".tt-dial li{margin:3px 0;color:#444}",
    ".tt-dial li.on{color:#111}",
    ".tt-dial .pts{display:inline-block;min-width:34px;font-weight:700;color:#6c5ce7}",
    ".tt-foot{padding:4px 10px 8px;color:#555;font-size:11px}",
    ".leaflet-tooltip.tt{padding:0;border:none;background:transparent;box-shadow:none}",
    ".leaflet-tooltip.tt:before{display:none}",
    ".card-grid{display:flex;flex-wrap:wrap}",
    "/* maps: never shorter than 560px, whatever the screen height */",
    ".leaflet.html-widget{min-height:560px;width:100% !important}",
    "/* touch screens cannot hover: show only the tap popup, not the hover card as well */",
    "@media (hover: none) { .leaflet-tooltip.tt{display:none !important} }",
    "/* phones: cards fit the screen */",
    "@media (max-width: 500px) { .tt-card,.tt-card.full{width:100%;max-width:340px;margin:6px 0} .leaflet-popup-content .tt-card{width:270px;box-shadow:none;margin:0} .leaflet-popup-content{margin:8px} }",
    "</style>"), collapse = "\n"))
  list(card = card, css = css, now = now, nl = nl, L = L, lv = lv, COL = COL, n_now = n_now, fmt_val = fmt_val)
}
