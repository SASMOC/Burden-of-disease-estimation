# =============================================================================
# assistant.R - "Ask" assistant for the Kenya Burden of Diseases app.
#
# A chat panel on every tab. Claude (Anthropic API) answers questions about what
# is on screen, finds conditions and figures, explains the methods and formulas,
# and can open a view in the Dashboard tab.
#
#   * The API key is read on the server from ANTHROPIC_API_KEY (an .Renviron file
#     next to app.R, or the user's ~/.Renviron). It never reaches the browser.
#     Without a key the panel explains how to add one and stays switched off.
#   * Only published aggregate tables reach the model: national and county
#     estimates by condition and method, the text of the view on screen, and the
#     Methods & data text (assistant_methods.txt). The confidential detailed table
#     (county x year x age x sex) is never sent.
#   * R has no official Anthropic SDK, so the Messages API is called over HTTPS
#     with httr2. Calls run asynchronously (ExtendedTask), so one user's question
#     does not hold up other users of the app.
#   * Each session may ask up to ASSIST$max_questions questions; token use is
#     shown under each answer.
# =============================================================================
library(httr2)
library(promises)

ASSIST <- list(
  model = "claude-opus-5-5",          # Claude Opus 5.5
  effort = "medium",                  # low | medium | high (cost against depth)
  max_tokens = 16000,
  max_rounds = 8,                     # tool-use rounds per question
  max_questions = 40,                 # per browser session
  url = "https://api.anthropic.com/v1/messages"
)
assistant_key <- function() Sys.getenv("ANTHROPIC_API_KEY")
if (!nzchar(assistant_key()) && file.exists(file.path(APP_DIR, ".Renviron"))) readRenviron(file.path(APP_DIR, ".Renviron"))

# ---- reference text and system prompt (stable, so it is cached by the API) ----
assistant_system <- function() {
  ref <- file.path(APP_DIR, "assistant_methods.txt")
  methods_txt <- if (file.exists(ref)) paste(readLines(ref, warn = FALSE, encoding = "UTF-8"), collapse = "\n") else "(Methods text not found.)"
  nat <- load_national()
  meth <- if (!is.null(nat)) paste(unique(nat$method), collapse = ", ") else "see methods"
  paste0(
"You are the assistant built into the Kenya Burden of Diseases Estimation Tool, made by the Centre for Epidemiological Modelling and Analysis (CEMA), University of Nairobi. You help health officials, analysts and reviewers find figures, read each view of the dashboard correctly, and understand the methods and formulas.

How to answer:
- Base every figure on a tool result or on the current-view text sent with the question. Never invent or estimate numbers yourself. If the data cannot answer the question, say so and suggest where to look.
- With every figure, name the method (for example Consensus or Triangulated), the measure, the place and the period. Figures are annual averages over the data window unless the view says otherwise.
- The method with the key Consensus is called Estimates from combined methods. Always use that name when writing to the reader; pass Consensus only when calling a tool.
- Explain in plain language first, then add technical detail where it helps. Use short paragraphs or bullet lists, and markdown tables to compare figures. Keep answers brief unless the user asks for depth.
- When explaining a formula, define each symbol and say what it means in practice.
- Write in the third person about the tool and its authors; do not say 'we'.
- Call the framework 'Kenya Burden of Diseases'. Never use the abbreviation GBD. IHME figures are for comparison only and are always labelled IHME.
- Point out caveats that change how a figure should be read: tracker records are facility events, not unique patients; Triangulated differs from Consensus; small counts are unstable; Bayesian figures come with 95% credible intervals; the mapping of conditions to causes is a draft; HIV and diabetes Triangulated figures are national totals of people living with the condition, shared to counties.
- Use the tools to look up figures. When the user wants to see something, or a view would make the answer clearer, call open_in_dashboard.
- Do not give medical advice about individual patients.

Methods available in the tables: ", meth, ".
Dashboard tabs (ids for open_in_dashboard): overview (Overview), home (Patient flow & hierarchy), cause (Cause summary), map (Map & counties), methods (Methods compared), cond (Conditions), fc (Forecast), tri (Triangulation), doc (Methods & data).

The text of the dashboard's Methods & data tab follows. It is the reference for methods, formulas, data sources and caveats.
<methods_and_data>
", methods_txt, "
</methods_and_data>")
}

# ---- tools: published aggregate tables only ---------------------------------
ASSIST_TOOLS <- list(
  list(name = "search_conditions",
       description = "Find conditions by ICD-11 code, condition name or cause name (case-insensitive, partial match). Returns up to 25 matches with the condition code, name, cause, and Consensus and Triangulated cases and deaths per year for Kenya. Use it first whenever the user names a disease in words.",
       input_schema = list(type = "object", properties = list(query = list(type = "string", description = "Code (e.g. 5A11), words of a condition name (e.g. 'type 2 diabetes') or a cause (e.g. 'neoplasms').")),
                           required = list("query"), additionalProperties = FALSE)),
  list(name = "condition_estimates",
       description = "All published figures for one condition, every method: cases, deaths, YLL, YLD, DALYs and rates per 100,000, for Kenya or for one county. Figures are annual averages over the data window.",
       input_schema = list(type = "object", properties = list(
         code = list(type = "string", description = "ICD-11 code of the condition, as returned by search_conditions."),
         county = list(type = "string", description = "County name, or 'Kenya' for the national figure.")),
         required = list("code", "county"), additionalProperties = FALSE)),
  list(name = "cause_estimates",
       description = "Totals for a cause (the cause each condition is mapped to, e.g. 'Diabetes mellitus', 'HIV/AIDS', 'Malaria'), summed over its conditions, every method, for Kenya or one county. Also lists the five largest conditions in the cause by Consensus cases.",
       input_schema = list(type = "object", properties = list(
         cause = list(type = "string", description = "Cause name or part of it."),
         county = list(type = "string", description = "County name, or 'Kenya'.")),
         required = list("cause", "county"), additionalProperties = FALSE)),
  list(name = "rank",
       description = "Rank conditions, causes or counties by a measure for one method. Counties are ranked over all conditions together; rates are per 100,000 people.",
       input_schema = list(type = "object", properties = list(
         by = list(type = "string", enum = list("conditions", "causes", "counties")),
         measure = list(type = "string", enum = list("cases", "deaths", "yll", "yld", "dalys", "prev_per_100k", "mort_per_100k", "daly_rate_per_100k")),
         method = list(type = "string", description = "Method name, e.g. Consensus, Triangulated, Bayesian, M1_Facility."),
         county = list(type = "string", description = "For conditions or causes: a county name, or 'Kenya'. Ignored when ranking counties."),
         n = list(type = "integer", description = "How many to list (1-30).")),
         required = list("by", "measure", "method", "county", "n"), additionalProperties = FALSE)),
  list(name = "open_in_dashboard",
       description = "Open a view in the Dashboard tab for the user: a tab, and optionally a condition, county, method and measure. Use empty strings for anything to leave unchanged.",
       input_schema = list(type = "object", properties = list(
         tab = list(type = "string", enum = list("overview", "home", "cause", "map", "methods", "cond", "fc", "tri", "doc")),
         condition = list(type = "string", description = "ICD-11 code, or empty."),
         county = list(type = "string", description = "County name, 'Kenya', or empty."),
         method = list(type = "string", description = "Method name, e.g. Consensus, or empty."),
         metric = list(type = "string", description = "One of cases, deaths, yll, yld, dalys, prev, mort, dalyr, or empty.")),
         required = list("tab", "condition", "county", "method", "metric"), additionalProperties = FALSE))
)

.ak <- function(x) sub("city$", "", gsub("[^a-z]", "", tolower(x)))
.is_kenya <- function(x) is.null(x) || !nzchar(x) || .ak(x) %in% c("kenya", "national", "all", "allcounties", "kenyaallcounties")
.r <- function(d) { for (v in names(d)) if (is.numeric(d[[v]])) set(d, j = v, value = round(d[[v]], if (grepl("100k", v)) 2 else 0)); d }
.tab <- function(d) if (!nrow(d)) "No rows." else paste(capture.output(fwrite(d, sep = "|")), collapse = "\n")

assistant_county_rows <- function(county) {
  cty <- load_county(); if (is.null(cty)) return(NULL)
  k <- .ak(county); hit <- unique(cty$ck[.ak(cty$ck) == k | startsWith(.ak(cty$ck), k)])
  if (length(hit) != 1) return(NULL)
  cty[ck == hit]
}

assistant_tool <- function(name, x) {
  nat <- load_national()
  if (is.null(nat)) return("The result tables are not available.")
  M <- c("cases", "deaths", "yll", "yld", "dalys", "prev_per_100k", "mort_per_100k", "daly_rate_per_100k")
  switch(name,
    search_conditions = {
      q <- tolower(trimws(x$query %||% "")); if (!nzchar(q)) return("Empty query.")
      u <- unique(nat[, .(cond, condition, gbd_cause)])
      words <- strsplit(q, "\\s+")[[1]]
      hit <- u[startsWith(tolower(cond), q) | Reduce(`&`, lapply(words, function(w) grepl(w, tolower(paste(condition, gbd_cause)), fixed = TRUE)))]
      if (!nrow(hit)) return(sprintf("No condition matches '%s'. Try fewer or different words, or an ICD-11 code.", x$query))
      v <- dcast(nat[cond %in% hit$cond & method %in% c("Consensus", "Triangulated")], cond ~ method, value.var = c("cases", "deaths"))
      out <- merge(hit, v, by = "cond", all.x = TRUE)
      out <- out[order(-get(intersect(c("cases_Triangulated", "cases_Consensus"), names(out))[1]))]
      out[, cond := toupper(cond)]
      paste0(nrow(hit), " match(es)", if (nrow(out) > 25) ", largest 25 shown" else "", ". Kenya, per year:\n", .tab(.r(head(out, 25))))
    },
    condition_estimates = {
      code <- tolower(trimws(x$code %||% ""))
      d <- if (.is_kenya(x$county)) nat[cond == code] else { cr <- assistant_county_rows(x$county); if (is.null(cr)) return(sprintf("County '%s' not found.", x$county)); cr[cond == code] }
      if (!nrow(d)) return(sprintf("No figures for code %s%s. Use search_conditions to find the code.", toupper(code), if (.is_kenya(x$county)) "" else paste(" in", x$county)))
      paste0(toupper(code), " - ", d$condition[1], " (cause: ", d$gbd_cause[1], "), ", if (.is_kenya(x$county)) "Kenya" else x$county, ", per year:\n",
             .tab(.r(d[, c("method", intersect(M, names(d))), with = FALSE])))
    },
    cause_estimates = {
      q <- tolower(trimws(x$cause %||% ""))
      d <- if (.is_kenya(x$county)) nat else { cr <- assistant_county_rows(x$county); if (is.null(cr)) return(sprintf("County '%s' not found.", x$county)); cr }
      causes <- unique(d$gbd_cause[!is.na(d$gbd_cause)])
      cs <- causes[tolower(causes) == q]; if (!length(cs)) cs <- causes[grepl(q, tolower(causes), fixed = TRUE)]
      if (!length(cs)) return(sprintf("No cause matches '%s'.", x$cause))
      if (length(cs) > 15) return(paste0(length(cs), " causes match; be more specific. Some matches: ", paste(head(cs, 15), collapse = "; ")))
      e <- d[gbd_cause %in% cs]
      sm <- function(g) g[, .(conditions = uniqueN(cond), cases = sum(cases, na.rm = TRUE), deaths = sum(deaths, na.rm = TRUE), yll = sum(yll, na.rm = TRUE),
                              yld = sum(yld, na.rm = TRUE), dalys = sum(dalys, na.rm = TRUE)), by = method]
      tot <- sm(e)
      split <- if (length(cs) > 1) paste0("\n\nBy cause, Consensus and Triangulated cases:\n", .tab(.r(dcast(e[method %in% c("Consensus", "Triangulated"), .(cases = sum(cases, na.rm = TRUE)), by = .(gbd_cause, method)], gbd_cause ~ method, value.var = "cases")))) else ""
      top <- e[method == "Consensus"][order(-cases)][1:min(5, .N), .(code = toupper(cond), condition, cause = gbd_cause, cases, deaths)]
      paste0("Cause: ", paste(cs, collapse = " + "), ", ", if (.is_kenya(x$county)) "Kenya" else x$county, ", per year, summed over its conditions (Bayesian covers only conditions with a fitted model):\n",
             .tab(.r(tot)), split, "\n\nLargest conditions by Consensus cases:\n", .tab(.r(top)))
    },
    rank = {
      ms <- x$measure; me <- x$method; n <- max(1, min(30, as.integer(x$n %||% 10)))
      if (!ms %in% M) return("Unknown measure.")
      if (!me %in% unique(nat$method)) return(paste("Unknown method. Methods:", paste(unique(nat$method), collapse = ", ")))
      if (x$by == "counties") {
        cty <- load_county(); if (is.null(cty)) return("County table not available.")
        base <- sub("_rate_per_100k$|_per_100k$", "", ms); base <- c(prev = "cases", mort = "deaths", daly = "dalys")[base] %|NA|% base
        d <- cty[method == me, .(v = sum(get(base), na.rm = TRUE), pop = pop[1]), by = ck]
        if (grepl("100k", ms)) d[, v := v / pop * 1e5]
        d <- d[order(-v)][1:min(n, .N), .(rank = .I, county = ck, value = v)]
        return(paste0("Counties by ", ms, ", ", me, ", all conditions, per year:\n", .tab(.r(d))))
      }
      d <- if (.is_kenya(x$county)) nat[method == me] else { cr <- assistant_county_rows(x$county); if (is.null(cr)) return(sprintf("County '%s' not found.", x$county)); cr[method == me] }
      if (x$by == "causes") {
        if (grepl("100k", ms)) return("Rank causes by a count (cases, deaths, yll, yld or dalys).")
        d <- d[!is.na(gbd_cause), .(v = sum(get(ms), na.rm = TRUE)), by = gbd_cause][order(-v)][1:min(n, .N), .(rank = .I, cause = gbd_cause, value = v)]
      } else d <- d[order(-get(ms))][1:min(n, .N), .(rank = .I, code = toupper(cond), condition, cause = gbd_cause, value = get(ms))]
      paste0(x$by, " by ", ms, ", ", me, ", ", if (.is_kenya(x$county)) "Kenya" else x$county, ", per year:\n", .tab(.r(d)))
    },
    paste("Unknown tool", name))
}
`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
`%|NA|%` <- function(a, b) ifelse(is.na(a), b, a)

# ---- one API request (returns a promise of the parsed response) -------------
assistant_request <- function(system_txt, messages) {
  body <- list(model = ASSIST$model, max_tokens = ASSIST$max_tokens,
               system = list(list(type = "text", text = system_txt, cache_control = list(type = "ephemeral"))),
               tools = ASSIST_TOOLS, messages = messages,
               output_config = list(effort = ASSIST$effort),
               cache_control = list(type = "ephemeral"),       # also cache the conversation so far
               fallbacks = "default")                          # re-run a declined request on a fallback model
  request(ASSIST$url) |>
    req_headers(`x-api-key` = assistant_key(), `anthropic-version` = "2023-06-01",
                `anthropic-beta` = "server-side-fallback-2026-07-01", .redact = "x-api-key") |>
    req_body_json(body, auto_unbox = TRUE, null = "null") |>
    req_timeout(600) |>
    req_retry(max_tries = 3, is_transient = function(r) resp_status(r) %in% c(429, 500, 502, 503, 504, 529)) |>
    req_error(is_error = function(r) FALSE) |>
    req_perform_promise()
}

# one question: loop over tool rounds; resolves to list(messages, text, opens, usage, error)
assistant_turn <- function(system_txt, messages, round = 1, opens = list(), usage = c(input = 0, output = 0, cache_read = 0)) {
  assistant_request(system_txt, messages) %...>% (function(resp) {
    st <- resp_status(resp); b <- tryCatch(resp_body_json(resp, simplifyVector = FALSE), error = function(e) NULL)
    if (st != 200 || is.null(b)) {
      msg <- switch(as.character(st), `401` = "The API key was not accepted. Check ANTHROPIC_API_KEY.",
                    `429` = "The assistant is busy (rate limit). Please try again in a minute.",
                    `529` = "The service is overloaded. Please try again shortly.",
                    paste0("The request failed (HTTP ", st, ")", if (!is.null(b$error$message)) paste0(": ", b$error$message) else "", "."))
      return(list(messages = messages, error = msg, opens = opens, usage = usage))
    }
    u <- b$usage
    usage <- usage + c(u$input_tokens %||% 0 + (u$cache_creation_input_tokens %||% 0), u$output_tokens %||% 0, u$cache_read_input_tokens %||% 0)
    messages <- c(messages, list(list(role = "assistant", content = b$content)))   # full content, unchanged
    if (identical(b$stop_reason, "refusal"))
      return(list(messages = messages, error = "The assistant declined this request.", opens = opens, usage = usage))
    if (identical(b$stop_reason, "tool_use") && round < ASSIST$max_rounds) {
      results <- lapply(Filter(function(k) identical(k$type, "tool_use"), b$content), function(k) {
        if (identical(k$name, "open_in_dashboard")) { opens[[length(opens) + 1]] <<- k$input; out <- "Opened in the Dashboard tab." }
        else out <- tryCatch(assistant_tool(k$name, k$input), error = function(e) paste("Tool error:", conditionMessage(e)))
        list(type = "tool_result", tool_use_id = k$id, content = out)
      })
      return(assistant_turn(system_txt, c(messages, list(list(role = "user", content = results))), round + 1, opens, usage))
    }
    txt <- paste(vapply(Filter(function(k) identical(k$type, "text"), b$content), function(k) k$text, ""), collapse = "\n\n")
    if (identical(b$stop_reason, "max_tokens")) txt <- paste0(txt, "\n\n*(The answer reached its length limit.)*")
    list(messages = messages, text = txt, opens = opens, usage = usage)
  }) %...!% (function(e) list(messages = messages, error = paste("Could not reach the assistant:", conditionMessage(e)), opens = opens, usage = usage))
}

# ---- UI ---------------------------------------------------------------------
assistant_ui <- function() tagList(
  tags$style(HTML("
    #ask-fab{position:fixed;right:22px;bottom:22px;z-index:1050;border-radius:999px;padding:11px 18px;font-weight:600;box-shadow:0 4px 16px rgba(8,72,135,.3)}
    #ask-panel{position:fixed;right:22px;bottom:80px;width:min(460px,calc(100vw - 44px));height:min(72vh,720px);z-index:1050;display:none;flex-direction:column;
      background:#fff;border:1px solid #dbe3ec;border-radius:14px;box-shadow:0 10px 32px rgba(8,72,135,.22);overflow:hidden}
    #ask-panel.open{display:flex}
    #ask-head{background:#084887;color:#fff;padding:10px 14px;display:flex;align-items:center;gap:8px}
    #ask-head b{flex:1;font-size:17px} #ask-head button{background:none;border:0;color:#fff;font-size:15px;cursor:pointer;opacity:.9}
    #ask-log{flex:1;overflow-y:auto;padding:12px 14px;font-size:15.5px;line-height:1.5}
    .ask-m{margin:8px 0;padding:9px 12px;border-radius:12px;max-width:92%;overflow-x:auto}
    .ask-u{background:#e8f5fc;margin-left:auto;white-space:pre-wrap} .ask-a{background:#f4f7fa;border:1px solid #eef3f8}
    .ask-a table{border-collapse:collapse;font-size:14px;margin:6px 0} .ask-a td,.ask-a th{border:1px solid #dbe3ec;padding:3px 6px;text-align:left}
    .ask-a p{margin:0 0 8px} .ask-a ul,.ask-a ol{margin:0 0 8px;padding-left:20px}
    .ask-n{font-size:12.5px;color:#7a8a9b;margin-top:4px} .ask-err{background:#fff4ec;border:1px solid #fe7501}
    #ask-chips{display:flex;flex-wrap:wrap;gap:6px;padding:0 14px 8px} #ask-chips button{font-size:13.5px;border:1px solid #dbe3ec;background:#fff;border-radius:999px;padding:4px 10px;cursor:pointer}
    #ask-form{display:flex;gap:8px;padding:10px 12px;border-top:1px solid #dbe3ec}
    #ask-q{flex:1;resize:none;border:1px solid #dbe3ec;border-radius:10px;padding:8px 10px;font:inherit;font-size:15.5px;height:62px}
    .ask-dots::after{content:'Thinking';animation:askd 1.2s steps(4,end) infinite} @keyframes askd{0%{content:'Thinking'}25%{content:'Thinking.'}50%{content:'Thinking..'}75%{content:'Thinking...'}}
  ")),
  tags$button(id = "ask-fab", class = "btn btn-primary", type = "button", "Ask about this page"),
  tags$div(id = "ask-panel", role = "dialog", `aria-label` = "Assistant",
    tags$div(id = "ask-head", tags$b("Ask the dashboard"), tags$button(id = "ask-clear", type = "button", title = "Start a new conversation", "New"),
             tags$button(id = "ask-close", type = "button", `aria-label` = "Close", HTML("&#x2715;"))),
    tags$div(id = "ask-log", tags$div(class = "ask-m ask-a", HTML(
      "<p>Ask about anything on this page: what a chart or table shows, how a figure was calculated, or where to find a condition or county.</p><p class='ask-n'>Answers come from Claude (Anthropic) using the published tables and the text on screen. Check important figures in the tables.</p>"))),
    tags$div(id = "ask-chips",
      tags$button(type = "button", "Explain this view"), tags$button(type = "button", "How is Consensus calculated?"),
      tags$button(type = "button", "Top 10 causes of death"), tags$button(type = "button", "Find diabetes in Nairobi")),
    tags$div(id = "ask-form", tags$textarea(id = "ask-q", placeholder = "Type a question and press Enter"),
             tags$button(id = "ask-send", type = "button", class = "btn btn-primary", "Send"))),
  tags$script(HTML("
  (function(){
    const $ = s => document.querySelector(s), log = () => $('#ask-log');
    let busy = false;
    const add = (cls, html) => { const d = document.createElement('div'); d.className = 'ask-m ' + cls; d.innerHTML = html; log().appendChild(d); log().scrollTop = 1e9; return d; };
    const esc = s => s.replace(/[&<>]/g, c => ({'&':'&amp;','<':'&lt;','>':'&gt;'}[c]));
    const frame = () => document.querySelector('#dash iframe');
    const tabName = () => { const a = document.querySelector('.navbar .nav-link.active'); return a ? a.textContent.trim() : ''; };
    function ask(q){
      q = (q || '').trim(); if (!q || busy) return; busy = true; $('#ask-send').disabled = true;
      add('ask-u', esc(q)); window._askWait = add('ask-a', '<span class=\"ask-dots\"></span>');
      const send = ctx => Shiny.setInputValue('ask_q', {q: q, app_tab: tabName(), ctx: ctx, n: Date.now()}, {priority: 'event'});
      const f = frame();
      if (f && f.offsetParent !== null && f.contentWindow) {
        const id = Math.random(); const t = setTimeout(() => { removeEventListener('message', h); send(null); }, 1500);
        const h = e => { if (e.data && e.data.type === 'bod-context' && e.data.id === id) { clearTimeout(t); removeEventListener('message', h); send(e.data.ctx); } };
        addEventListener('message', h); f.contentWindow.postMessage({type: 'bod-context', id: id}, '*');
      } else send(null);
    }
    $('#ask-fab').onclick = () => { $('#ask-panel').classList.toggle('open'); $('#ask-q').focus(); };
    $('#ask-close').onclick = () => $('#ask-panel').classList.remove('open');
    $('#ask-clear').onclick = () => { if (busy) return; log().querySelectorAll('.ask-m').forEach((m, i) => { if (i) m.remove(); }); Shiny.setInputValue('ask_clear', Date.now(), {priority: 'event'}); };
    $('#ask-send').onclick = () => { ask($('#ask-q').value); $('#ask-q').value = ''; };
    $('#ask-q').addEventListener('keydown', e => { if (e.key === 'Enter' && !e.shiftKey) { e.preventDefault(); $('#ask-send').click(); } });
    $('#ask-chips').onclick = e => { const b = e.target.closest('button'); if (b) ask(b.textContent); };
    Shiny.addCustomMessageHandler('ask-answer', m => {
      if (window._askWait) window._askWait.remove();
      add('ask-a' + (m.error ? ' ask-err' : ''), m.html + (m.note ? '<div class=\"ask-n\">' + m.note + '</div>' : ''));
      busy = false; $('#ask-send').disabled = false;
    });
    // open a view in the Dashboard tab once its page is ready
    Shiny.addCustomMessageHandler('ask-open', o => {
      let tries = 0;
      (function go(){ const f = frame(); const w = f && f.contentWindow;
        if (w && w.render && w.document.readyState === 'complete' && f.offsetParent !== null) { w.postMessage(Object.assign({type: 'bod-open'}, o), '*'); return; }
        if (++tries < 40) setTimeout(go, 250); })();
    });
  })();"))
)

# ---- server -----------------------------------------------------------------
assistant_server <- function(input, output, session) {
  msgs <- reactiveVal(list()); asked <- reactiveVal(0)
  sys_txt <- NULL
  reply <- function(html, note = NULL, error = FALSE) session$sendCustomMessage("ask-answer", list(html = html, note = note, error = error))
  md <- function(x) commonmark::markdown_html(x, extensions = c("table", "strikethrough", "autolink", "tagfilter"))

  task <- ExtendedTask$new(function(system_txt, messages) assistant_turn(system_txt, messages))

  observeEvent(input$ask_clear, msgs(list()))
  observeEvent(input$ask_q, {
    q <- input$ask_q
    if (!nzchar(assistant_key()))
      return(reply(md("The assistant is not switched on: it needs an Anthropic API key. Add a line `ANTHROPIC_API_KEY=...` to a file named `.Renviron` next to `app.R` (or to your own `~/.Renviron`), then restart the app."), error = TRUE))
    if (asked() >= ASSIST$max_questions) return(reply(md("This session has reached its limit of questions. Reload the page to start again."), error = TRUE))
    if (task$status() == "running") return(reply(md("Please wait for the current answer."), error = TRUE))
    asked(asked() + 1)
    if (is.null(sys_txt)) sys_txt <<- assistant_system()
    ctx <- q$ctx
    where <- if (!is.null(ctx)) paste0("The user is on the Dashboard tab, view '", ctx$tab, "'. Selections: cause = ", ctx$cause %||% "", "; condition = ", ctx$condition %||% "none",
                                       "; method = ", ctx$method, "; measure = ", ctx$metric, "; place = ", ctx$place, "; data window = ", ctx$window, ".\nText of the view",
                                       if (isTRUE(ctx$view_text_cut)) " (first 20,000 characters; the view is longer)" else "", ":\n", ctx$view_text)
             else paste0("The user is on the '", q$app_tab %||% "", "' tab of the app (not the Dashboard tab), so no view text is available.")
    content <- paste0("<current_view>\n", where, "\n</current_view>\n\n", q$q)
    task$invoke(sys_txt, c(msgs(), list(list(role = "user", content = content))))
  })
  observeEvent(task$result(), {
    r <- task$result()
    msgs(r$messages)
    for (o in r$opens) {
      if (!identical(input$nav, "Dashboard")) bslib::nav_select("nav", "Dashboard", session = session)
      session$sendCustomMessage("ask-open", Filter(function(v) is.character(v) && nzchar(v), o))
    }
    note <- sprintf("Claude Opus 5.5 · %s input tokens (%s from cache) · %s output tokens", format(r$usage[["input"]], big.mark = ","),
                    format(r$usage[["cache_read"]], big.mark = ","), format(r$usage[["output"]], big.mark = ","))
    if (!is.null(r$error)) reply(md(r$error), note, error = TRUE) else reply(md(r$text), note)
  })
}
