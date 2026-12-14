# Helpers that turn the public snapshot (data/*.csv) into page components.
# Content lives in the CSVs; look and feel lives in theme.scss. Edit section definitions here.
if (!isTRUE(l10n_info()[["UTF-8"]])) invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))  # keep accented names intact
suppressPackageStartupMessages({ library(readr); library(dplyr); library(htmltools) })
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a   # base R has it from 4.4 only

# Which snapshot a page shows. A page sets DOMAIN before sourcing this file; the default is the AI set in
# data/, and any other domain reads data/<domain>/. Paths start at the project root so pages in
# subfolders work (Quarto runs each page from its own folder).
ROOT   <- { d <- getwd(); while (!file.exists(file.path(d, "_quarto.yml")) && dirname(d) != d) d <- dirname(d); d }
DOMAIN <- get0("DOMAIN", ifnotfound = "ai")
DATA_DIR <- if (DOMAIN == "ai") file.path(ROOT, "data") else file.path(ROOT, "data", DOMAIN)

rd <- function(name) read_csv(file.path(DATA_DIR, paste0(name, ".csv")),
                              col_types = cols(.default = col_character()), na = character())
rd_opt <- function(name) if (file.exists(file.path(DATA_DIR, paste0(name, ".csv")))) rd(name) else NULL   # not every domain has every table
entries  <- rd("entries");  adopters <- rd("adopters"); events <- rd("events")
glossary <- rd("glossary"); chains   <- rd("chains")
firms    <- rd_opt("firms")
certifiers <- rd_opt("certifiers")
jurisdictions <- rd_opt("jurisdictions")
ASOF <- readLines(file.path(DATA_DIR, "asof.txt"), warn = FALSE)[1]

fmt_date <- function(x) {
  vapply(x, function(s) {
    if (is.na(s) || s == "") return("")
    p <- strsplit(s, "-")[[1]]; m <- month.abb
    paste0(if (length(p) >= 3) paste0(as.integer(p[3]), " ") else "",
           if (length(p) >= 2) paste0(m[as.integer(p[2])], " ") else "", p[1])
  }, character(1), USE.NAMES = FALSE)
}

# Dates written inside free text ("as of 2024-10-21") shown as "21 Oct 2024"; the data keep ISO dates
fmt_dates_in <- function(x) {
  m <- gregexpr("\\b\\d{4}-\\d{2}-\\d{2}\\b", x)
  regmatches(x, m) <- lapply(regmatches(x, m), fmt_date)
  x
}

# Directory sections: which categories go where, and their colour variable (defined in theme.scss)
SECTIONS <- list(
  list(key = "scheme", title = "Certification schemes", col = "var(--c-scheme)",
       blurb = "Voluntary programs an organization or product can be certified or listed under.",
       cats = "Certification scheme"),
  list(key = "people", title = "Credentials for individuals", col = "var(--c-credential)",
       blurb = "Certifications held by people, not organizations: one signal of who is qualified to audit or govern AI.",
       cats = "Individual credential"),
  list(key = "reg", title = "Regulatory regimes", col = "var(--c-reg)",
       blurb = "Laws and government programs that require, reward or structure third-party checks.",
       cats = "Regulatory regime"),
  list(key = "infra", title = "Standards, frameworks and infrastructure", col = "var(--c-infra)",
       blurb = "Standards for auditors, audit frameworks, standard-setting bodies and verification databases.",
       cats = c("Auditor standard", "Audit framework", "Standard-setting body", "Registry / database")),
  list(key = "dir", title = "Market directories", col = "var(--c-dir)",
       blurb = "Other lists of providers; useful but mostly self-reported.", cats = "Market directory")
)
section_of <- function(cat) Filter(function(s) cat %in% s$cats, SECTIONS)[[1]]

scope_group <- function(s) ifelse(grepl("^EU", s), "EU", ifelse(grepl("^US", s), "US",
                         ifelse(grepl("^UK", s), "UK", ifelse(grepl("^South Korea|^Germany", s), "Other national", "Global"))))

# Short owner label for group headings: drop parenthetical asides ("BSI (also a certification body)" -> "BSI")
owner_name <- function(x) trimws(sub("\\s*\\(.*$", "", sub("\\s*/.*$", "", x)))

# Main link for an entry: the owner's or regulator's own page; falls back to the source it was checked against
main_url <- function(e) if (!is.null(e$official_url) && nzchar(e$official_url)) e$official_url else e$source_url
domain_of <- function(u) sub("^www\\.", "", sub("^https?://([^/]+).*$", "\\1", u))

link_or_text <- function(txt, url) if (nzchar(url)) tags$a(href = url, txt) else txt

# Assurance focus tag (entries$focus, curator-coded). Only security and both are tagged, since most entries
# are governance; the tag links to the Overview comparison. No tag if the column is not exported yet.
FOCUS_LABELS <- c(security = "Security focus", both = "Governance and security")
focus_tag <- function(e) {
  f <- if (is.null(e$focus)) "" else e$focus
  if (!f %in% names(FOCUS_LABELS)) return(NULL)
  tags$a(class = "tg focus", href = "index.html#governance-vs-security", title = "How governance and security assurance differ",
         FOCUS_LABELS[[f]])
}

entry_card <- function(e) {
  s <- section_of(e$category)
  ads <- adopters[adopters$entry == e$id, ]
  live <- grepl("^(Active|Published|Enacted|In force)", e$status)
  fact <- function(label, val) if (nzchar(val)) tagList(tags$dt(label), tags$dd(val))
  text <- tolower(paste(c(unlist(e), ads$org), collapse = " "))
  tags$article(
    class = "card aia f-item", style = paste0("--c:", s$col),
    `data-type` = s$key, `data-otype` = e$owner_type, `data-scope` = scope_group(e$scope), `data-text` = text,
    `data-focus` = if (is.null(e$focus)) NULL else e$focus,
    tags$h3(tags$a(href = main_url(e), e$name)),
    tags$p(class = "sub", paste("Run by", e$owner)),
    tags$div(class = "tags",
      tags$span(class = "tg", e$owner_type),
      tags$span(class = "tg", paste("HQ:", e$hq)),
      tags$span(class = "tg", paste("Applies:", e$scope)),
      tags$span(class = paste("tg", if (live) "live" else if (e$status == "Proposed") "proposed" else "other"), e$status),
      focus_tag(e)),
    tags$dl(class = "facts lead", fact("Covers", e$certifies)),
    tags$details(class = "more", tags$summary("Details"),
      tags$dl(class = "facts",
        fact("How", e$assurance), fact("Who checks", e$auditor_gatekeeper),
        if (nzchar(e$registry)) tagList(tags$dt("Registry"), tags$dd(link_or_text(e$registry, e$registry_url))),
        fact("Key dates", e$key_dates),
        # Always shown, so every card states its source; when it is the main link, say so
        if (nzchar(e$source_url))
          tagList(tags$dt("Checked against"), tags$dd(tags$a(href = e$source_url, domain_of(e$source_url)),
            if (e$source_url == main_url(e)) tags$span(class = "muted", " (the main link above)")))),
      if (s$key %in% c("scheme", "people")) tags$div(class = "used", tags$b(if (s$key == "people") "Held by" else "Used by"),
        if (nrow(ads)) lapply(seq_len(nrow(ads)), function(i) tags$a(class = "chip", href = ads$source_url[i], title = ads$detail[i],
                                                                       ads$org[i], " ", tags$small(fmt_date(ads$date[i]))))
        else tags$span(class = "muted", "No named examples confirmed yet")),
      if (nzchar(e$notes)) tags$p(class = "note", e$notes))
  )
}

directory_sections <- function() {
  tagList(lapply(SECTIONS, function(s) {
    rows <- entries[entries$category %in% s$cats, ]
    if (!nrow(rows)) return(NULL)
    # Group by owner: owners with several entries in a section get a full-width label above their cards
    rows <- rows[order(tolower(rows$owner), rows$name), ]
    groups <- split(rows, factor(rows$owner, levels = unique(rows$owner)))
    # single-entry owners first (they flow together), then labelled owner groups
    groups <- groups[order(sapply(groups, nrow) > 1)]
    cards <- lapply(groups, function(g) {
      cs <- lapply(split(g, seq_len(nrow(g))), entry_card)
      if (nrow(g) < 2) return(cs)
      tags$div(class = "ogroup f-group", tags$div(class = "ohead", owner_name(g$owner[1]), tags$span(paste(nrow(g), "entries"))), cs)
    })
    tags$section(class = "sec f-group", id = paste0("sec-", s$key), style = paste0("--c:", s$col),
      tags$div(class = "sechead", tags$h2(s$title), tags$p(paste0(nrow(rows), " \u00b7 ", s$blurb))),
      tags$div(class = "grid", cards))
  }))
}

# Search-first Directory: with no search or filter the page shows only this bar and a category menu;
# cards appear once the visitor searches, filters or picks a category (assets/filter.html).
directory_search <- function() {
  ot <- sort(unique(entries$owner_type)); sc <- c("Global", "EU", "US", "UK", "Other national")
  secs <- Filter(function(s) any(entries$category %in% s$cats), SECTIONS)
  fg <- firm_groups()
  n_cb <- if (is.null(certifiers)) 0 else nrow(certifiers)
  n_sec <- function(s) sum(entries$category %in% s$cats)
  tile <- function(value, title, n, blurb, col) tags$button(type = "button", class = "tile", `data-pick` = value,
    style = paste0("--c:", col), tags$b(title), tags$span(class = "n", n), tags$small(blurb))
  tagList(
    tags$div(class = "controls",
      tags$input(class = "form-control f-q", type = "search", placeholder = "Search the directory",
                 `aria-label` = "Search the directory"),
      tags$select(class = "form-select f-type", `aria-label` = "Filter by category",
        tags$option(value = "", "Category: any"),
        tags$optgroup(label = "Schemes, credentials and rules", lapply(secs, function(s) tags$option(value = s$key, s$title))),
        if (n_cb) tags$optgroup(label = "Certification bodies", tags$option(value = CERT_GROUP$key, CERT_GROUP$title)),
        if (length(fg)) tags$optgroup(label = "Firms", lapply(fg, function(g) tags$option(value = paste0("firms-", g$key), g$title)))),
      tags$select(class = "form-select f-otype", `aria-label` = "Filter by who runs it",
                  tags$option(value = "", "Run by: anyone"), lapply(ot, tags$option)),
      tags$select(class = "form-select f-scope", `aria-label` = "Filter by geographic scope",
                  tags$option(value = "", "Applies: anywhere"), lapply(sc, tags$option)),
      if (length(fg)) tags$select(class = "form-select f-role", `aria-label` = "Filter firms by role",
                  tags$option(value = "", "Firm role: any"),
                  lapply(names(ROLE_LABELS), function(r) tags$option(value = r, ROLE_LABELS[[r]])))),
    tags$p(class = "muted f-status",
      tags$span(class = "f-count", role = "status"),
      tags$button(type = "button", class = "f-clear", hidden = NA, "Clear and show categories")),
    tags$div(class = "f-menu",
      tags$h2("Schemes, credentials and rules"),
      tags$div(class = "tiles", lapply(secs, function(s) tile(s$key, s$title, n_sec(s), s$blurb, s$col))),
      if (n_cb) tagList(
        tags$h2("Certification bodies"),
        tags$div(class = "tiles", tile(CERT_GROUP$key, CERT_GROUP$title, n_cb, CERT_GROUP$blurb, CERT_GROUP$col))),
      if (length(fg)) tagList(
        tags$h2("Firms"),
        tags$div(class = "tiles", lapply(fg, function(g) tile(paste0("firms-", g$key), g$title, g$n,
          if (is.null(g$label)) g$blurb else paste(g$blurb, "They do not issue certificates or audit opinions."),
          g$col %||% "var(--aia-sky)"))))))
}

hero_chain <- function() {
  roles <- c("Writes the standard", "Approves the auditors", "Assesses", "Issues the certificate", "Makes it checkable")
  tagList(
    tags$div(class = "chain", role = "img",
             `aria-label` = "The assurance chain: write the standard, approve the auditors, assess, issue the certificate, make it checkable.",
      lapply(seq_along(roles), function(i) tags$div(class = "pill", tags$b(i), tags$span(roles[i])))))
}

chain_key <- function() {
  tags$div(class = "key",
      tags$span(tags$span(class = "dot", style = "background:#edf1fd; box-shadow: inset 0 0 0 1px #1e3a8a"), "Separate party fills the link"),
      tags$span(tags$span(class = "dot", style = "background:#fcebe6; box-shadow: inset 0 0 0 1px #8a2a14"), "Scheme owner fills the link itself"),
      tags$span(tags$span(class = "dot", style = "border:1px dashed var(--aia-muted)"), "No one, or not yet"))
}

scheme_chains <- function() {
  ch <- chains |> mutate(order = as.numeric(order), link = as.integer(link)) |> arrange(order, link)  # fractional orders slot siblings together
  roles <- ch |> distinct(link, role) |> arrange(link)
  head_row <- tags$div(class = "crow chead", `aria-hidden` = "true",
    tags$div(class = "cname", "Scheme"),
    tags$div(class = "links", lapply(seq_len(nrow(roles)), function(i)
      tags$div(class = "lkh", tags$b(roles$link[i]), roles$role[i]))))
  tagList(head_row, lapply(split(ch, ch$order), function(d) {
    tags$div(class = "crow",
      tags$div(class = "cname", d$label[1], tags$small(d$subtitle[1])),
      tags$div(class = "links", lapply(seq_len(nrow(d)), function(i)
        tags$div(class = paste("lk", switch(d$coding[i], self = "self", none = "none", "")), tags$b(d$role[i]), d$filled_by[i]))))
  }))
}

milestone_list <- function() {
  ev <- events[order(events$event_date, decreasing = TRUE), ]
  tags$ul(class = "ev", lapply(seq_len(nrow(ev)), function(i) tags$li(
    tags$span(class = "d", if (nzchar(ev$event_date[i])) fmt_date(ev$event_date[i]) else "Date n/a"),
    tags$a(href = ev$source_url[i], ev$org[i]), ": ", ev$event[i], " ",
    tags$span(class = "muted", "(", scheme_link(ev$scheme[i]), ")"))))
}

# A milestone's scheme links to a directory search when some entry's name contains it; otherwise plain text
scheme_link <- function(sch) {
  if (!nzchar(sch) || !any(grepl(sch, entries$name, fixed = TRUE))) return(sch)
  tags$a(href = paste0("directory.html?find=", gsub("%20", "+", utils::URLencode(sch, reserved = TRUE))), sch)
}

GLOSS_GROUPS <- list(
  "Key terms" = "Term",
  "Standards bodies" = "Standards body",
  "Accreditation" = c("Accreditation body", "Accreditation network"),
  "Nonprofits, associations and consortia" = c("Industry nonprofit", "Professional association", "Industry consortium"),
  "Companies and audit firms" = c("Company", "Audit firm"),
  "Government" = "Government")

# Who-does-what diagram (assets/roles.svg); boxes link to glossary anchors
roles_diagram <- function() {
  tags$figure(class = "roles", style = "overflow-x:auto; margin: 8px 0 28px",
    HTML(paste(readLines(file.path(ROOT, "assets/roles.svg"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")),
    # Quarto's nav script calls a.href.replace() on every <a>; an SVG link's href is not a string, so it threw and
    # skipped its link fix-ups. Give the diagram's links a string href before that script runs.
    tags$script(HTML("document.querySelectorAll('figure.roles svg a').forEach(function (a) { Object.defineProperty(a, 'href', { configurable: true, get: function () { return a.getAttribute('href'); }, set: function (v) { a.setAttribute('href', v); } }); });")))
}

glossary_sections <- function() {
  tagList(lapply(names(GLOSS_GROUPS), function(h) {
    g <- glossary[glossary$kind %in% GLOSS_GROUPS[[h]], ]
    if (!nrow(g)) return(NULL)
    g <- g[order(g$term), ]
    tags$section(class = "sec f-group", style = "--c:var(--aia-sky)",
      tags$div(class = "sechead", tags$h2(h), tags$p(nrow(g))),
      tags$div(class = "gl", lapply(seq_len(nrow(g)), function(i) tags$div(
        class = "gi f-item", id = paste0("g-", g$id[i]), `data-text` = tolower(paste(g$term[i], g$kind[i], g$desc[i])),
        tags$h3(g$term[i]), tags$p(class = "k", paste0(g$kind[i], if (nzchar(g$hq[i])) paste0(" \u00b7 ", g$hq[i]) else "")),
        tags$p(g$desc[i])))))
  }))
}


# ---- Firms (assurance providers) -------------------------------------------------
ROLE_LABELS <- c(auditor = "Auditor", certifier = "Certifier", consulting = "Consulting", tooling = "Software",
                 scheme_owner = "Scheme owner", insurer = "Insurer", other = "Other")
IAPP_LABELS <- c(AA = "Assurance and auditing", CA = "Consulting and advisory", PC = "Policy and compliance",
                 TE = "Technical assessments and evaluations")
FIRM_GROUPS <- list(
  list(key = "assess", title = "Audit or certify clients",
       blurb = "Independently assess clients' AI and report findings, or issue a certificate or mark.",
       test = function(r) any(r %in% c("auditor", "certifier"))),
  list(key = "insure", title = "Insure or warrant AI performance",
       blurb = "Price AI risk from their own technical review and back it with insurance.",
       test = function(r) "insurer" %in% r),
  list(key = "criteria", title = "Write the criteria",
       blurb = "Publish audit criteria or frameworks that others assess against.",
       test = function(r) "scheme_owner" %in% r),
  # Context, not assurance: listed because buyers meet these firms in the same market. The label and note
  # say so on the section and on every card, so a card seen alone in a search result still carries it.
  list(key = "prepare", title = "Advisory and tooling",
       blurb = "Software and consulting that help organizations prepare for assessment.",
       col = "var(--c-advisory)",
       label = "Advisory and tooling: does not issue certificates or audit opinions",
       note = paste("Listed as context: these firms are part of the market that buyers of AI assurance encounter.",
                    "They are not assurers, and listing them says nothing about accreditation."),
       test = function(r) TRUE))

split_list <- function(x) { t <- trimws(unlist(strsplit(x, ";"))); t[nzchar(t)] }

# Turn bare URLs inside a sentence into short links (shown as their domain)
linkify <- function(txt) {
  m <- gregexpr("https?://[^ ;,]+[^ ;,.)'\"]", txt)[[1]]
  if (m[1] == -1) return(txt)
  urls <- regmatches(txt, list(m))[[1]]; rest <- regmatches(txt, list(m), invert = TRUE)[[1]]
  out <- list(rest[1])
  for (i in seq_along(urls)) out <- c(out, list(tags$a(href = urls[i], domain_of(urls[i])), rest[i + 1]))
  tagList(out)
}

# Does every scheme this firm is linked to lack an auditor-approval step (chain link 2 coded "none")?
no_route <- function(ids) {
  if (!length(ids)) return(FALSE)
  l2 <- chains[chains$entry %in% ids & chains$link == "2", ]
  nrow(l2) == length(ids) && all(l2$coding == "none")
}

accreditation_tag <- function(f, ids) {
  if (f$accredited == "yes") return(tags$span(class = "tg live", "Accredited"))
  if (f$accredited == "none found") {
    if (no_route(ids)) return(tags$span(class = "tg other", "No accreditation route for this work"))
    return(tags$span(class = "tg other", paste0("No accreditation found (checked ", fmt_date(f$observed_date), ")")))
  }
  NULL
}

firm_card <- function(f, g = NULL) {
  roles <- split_list(f$roles); ids <- split_list(f$linked_entries)
  iapp <- split_list(f$iapp_categories)
  linked <- entries[match(ids, entries$id), ]
  fact <- function(label, val) if (length(val) && !identical(val, "")) tagList(tags$dt(label), tags$dd(val))
  tags$article(
    class = paste("card aia f-item", if (!is.null(g$label)) "advisory"), style = paste0("--c:", g$col %||% "var(--aia-sky)"),
    `data-roles` = paste(roles, collapse = "|"), `data-text` = tolower(paste(c(unlist(f), linked$name), collapse = " ")),
    tags$h4(tags$a(href = f$official_url, f$firm)),
    tags$p(class = "sub", f$country),
    if (!is.null(g$label)) tags$p(class = "role-label", g$label),
    tags$div(class = "tags",
      lapply(roles, function(r) tags$span(class = "tg", ROLE_LABELS[[r]])),
      accreditation_tag(f, ids)),
    tags$details(class = "more", tags$summary("Details"),
      tags$dl(class = "facts",
        fact("What we found", linkify(f$link_basis)),
        if (nrow(linked)) fact("Linked to", tagList(lapply(seq_len(nrow(linked)), function(i)
          tags$span(if (i > 1) "; ", tags$a(href = main_url(linked[i, ]), linked$name[i]))))),
        if (f$accredited == "yes") fact("Accreditation",
          tagList(f$accreditation_detail, if (nzchar(f$accreditation_source)) tagList(" ", tags$a(href = f$accreditation_source, "Source")))),
        fact("IAPP lists it as", paste(IAPP_LABELS[iapp], collapse = "; ")),
        fact("Checked", fmt_date(f$observed_date))))
  )
}

# Each firm goes in the first FIRM_GROUPS entry whose test it passes; empty groups are dropped
firm_groups <- function() {
  if (is.null(firms) || !nrow(firms)) return(list())
  rl <- lapply(firms$roles, split_list)
  grp <- vapply(rl, function(r) Position(function(g) g$test(r), FIRM_GROUPS), integer(1))
  out <- lapply(seq_along(FIRM_GROUPS), function(k) {
    rows <- firms[grp == k, ]
    c(FIRM_GROUPS[[k]], list(rows = rows[order(tolower(rows$firm)), ], n = nrow(rows)))
  })
  Filter(function(g) g$n > 0, out)
}

# `lede` is the page's note on where the firm list comes from; it shows whenever firm results show
firm_sections <- function(lede = NULL) {
  fg <- firm_groups()
  if (!length(fg)) return(NULL)
  tags$div(class = "f-group firms", id = "firms",
    tags$h2("Firms"), if (!is.null(lede)) tags$p(class = "lede", lede),
    lapply(fg, function(g) {
      # Collapsed by default; the filter script opens groups with matches while a search or filter is active
      tags$details(class = paste("sec f-group fgroup", if (!is.null(g$label)) "advisory"), id = paste0("firms-", g$key),
        style = paste0("--c:", g$col %||% "var(--aia-sky)"),
        tags$summary(class = "sechead", tags$h3(g$title, if (!is.null(g$label)) tags$span(class = "role-label", "Does not certify or audit")),
                     tags$p(paste0(g$n, " \u00b7 ", g$blurb))),
        if (!is.null(g$note)) tags$p(class = "sec-note", g$note),
        tags$div(class = "grid", lapply(split(g$rows, seq_len(g$n)), function(f)
          tagAppendAttributes(firm_card(f, g), `data-type` = paste0("firms-", g$key)))))
    }))
}


# ---- Certification bodies -----------------------------------------------------------
# Bodies that issue certificates under a listed scheme. Only rows the curator verified are exported.
CERT_GROUP <- list(key = "certifiers", title = "Certification bodies", col = "var(--aia-sky)",
  blurb = "Organizations that issue certificates under a listed scheme, with their accreditation status.")

# "Applicant" gets its own amber tag so it never reads as accredited
cert_tag <- function(cb) switch(cb$accredited,
  yes = tags$span(class = "tg live", "Accredited"),
  applicant = tags$span(class = "tg proposed", "Applicant"),
  `none found` = tags$span(class = "tg other", paste0("No accreditation found (checked ", fmt_date(cb$observed_date), ")")),
  NULL)

cert_card <- function(cb) {
  ids <- split_list(cb$schemes)
  sch <- entries[entries$id %in% ids, ]
  fact <- function(label, val) if (length(val) && !identical(val, "")) tagList(tags$dt(label), tags$dd(val))
  tags$article(
    class = "card aia f-item", style = paste0("--c:", CERT_GROUP$col), `data-type` = CERT_GROUP$key,
    `data-text` = tolower(paste(c(unlist(cb), sch$name), collapse = " ")),
    tags$h3(link_or_text(cb$certifier, cb$official_url)),
    tags$p(class = "sub", cb$country),
    tags$div(class = "tags", cert_tag(cb)),
    tags$details(class = "more", tags$summary("Details"),
      tags$dl(class = "facts",
        if (nrow(sch)) fact("Schemes", tagList(lapply(seq_len(nrow(sch)), function(i)
          tags$span(if (i > 1) "; ", tags$a(href = main_url(sch[i, ]), sch$name[i]))))),
        fact(if (cb$accredited == "applicant") "Applied to" else "Accreditation body", cb$accreditation_body),
        fact(if (cb$accredited == "applicant") "Application" else "Accreditation",
          tagList(fmt_dates_in(cb$accreditation_detail), if (nzchar(cb$accreditation_source)) tagList(" ", tags$a(href = cb$accreditation_source, "Source")))),
        fact("Checked", fmt_date(cb$observed_date))))
  )
}

# `lede` is the page's note on where the list comes from; it shows whenever certifier results show
cert_sections <- function(lede = NULL) {
  if (is.null(certifiers) || !nrow(certifiers)) return(NULL)
  rows <- certifiers[order(tolower(certifiers$certifier)), ]
  tags$section(class = "sec f-group", id = CERT_GROUP$key, style = paste0("--c:", CERT_GROUP$col),
    tags$div(class = "sechead", tags$h2(CERT_GROUP$title), tags$p(paste0(nrow(rows), " \u00b7 ", CERT_GROUP$blurb))),
    if (!is.null(lede)) tags$p(class = "lede", lede),
    tags$div(class = "grid", lapply(split(rows, seq_len(nrow(rows))), cert_card)))
}

# ---- Jurisdiction map (Overview) ---------------------------------------------------
# Data is embedded as CSV; drawing and hover live in assets/map.html (d3 + topojson from jsDelivr)
jurisdiction_map <- function() {
  if (is.null(jurisdictions) || !nrow(jurisdictions)) return(NULL)
  csv <- paste(readLines(file.path(DATA_DIR, "jurisdictions.csv"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  tagList(
    tags$div(id = "jmap", class = "jmap",
      tags$div(class = "jmap-bar",
        tags$div(class = "jmap-view", role = "group", `aria-label` = "Map view",
          tags$button(type = "button", class = "on", `data-view` = "world", `aria-pressed` = "true", "World"),
          tags$button(type = "button", `data-view` = "us", `aria-pressed` = "false", "United States")),
        tags$div(class = "jmap-legend")),
      tags$div(class = "jmap-canvas"),
      tags$div(class = "jmap-tip", role = "status")),
    tags$script(id = "jur-data", type = "text/csv", HTML(csv)),
    HTML(paste(readLines(file.path(ROOT, "assets/map.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")))
}

# ---- Structured data -------------------------------------------------------------
# schema.org Dataset for the Directory; dates and citation follow the snapshot so they never go stale
dataset_jsonld <- function() {
  esc <- function(x) gsub('"', '\\\\"', x, fixed = TRUE)
  cite <- paste0("Kaplan, S. M. (", substr(ASOF, 1, 4), "). Assurance Atlas: A directory of AI governance certification ",
                 "schemes, auditor-accreditation routes and registries (snapshot ", fmt_date(ASOF), ").")
  json <- paste0('{"@context": "https://schema.org", "@type": "Dataset", "name": "Assurance Atlas AI directory", ',
    '"description": "A directory of AI governance certification schemes, credentials for individuals, regulatory regimes, ',
    'standards and registries, certification bodies with their accreditation status, and related firms. Not exhaustive.", ',
    '"url": "https://assuranceatlas.org/ai/directory.html", "dateModified": "', ASOF, '", "version": "', ASOF, '", ',
    '"isAccessibleForFree": true, "creator": {"@id": "https://assuranceatlas.org/#curator"}, ',
    '"citation": "', esc(cite), '"}')
  tags$script(type = "application/ld+json", HTML(json))
}
