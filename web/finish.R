# Retain the app's original layout and navigation without loading Shiny.
body <- gsub("tab-[0-9]+-", "panel-", body)
body <- gsub(' data-tabsetid="[0-9]+"', '', body)
body <- gsub('href="#panel-', 'class="nav-link" href="#panel-',body,fixed=TRUE)
body <- sub('class="nav-link"', 'class="nav-link active"',body,fixed=TRUE)
body <- sub('data-display-if="true"', 'data-display-if="true" data-open',body,fixed=TRUE)
body <- sub('class="shiny-download-link disabled" href="" target="_blank" download aria-disabled="true" tabindex="-1"', 'href="#"',body,fixed=TRUE)
# Hide conditional content from the first paint. Embed the initial table and
# inputs so users can read and make their first selection immediately.
insert <- function(id, content) {
  tag <- paste0('<div id="',id,'" class="shiny-html-output">')
  stopifnot(grepl(tag,body,fixed=TRUE))
  body <<- sub(tag,paste0(tag,content),body,fixed=TRUE)
}
insert("first_trials",initial$first_trials)
insert("q1a",common$q1a$form)
nav <- readLines("www/scenes.js")
nav <- nav[seq_len(grep("The notes are fetched",nav)-1)]
nav <- sub("Shiny.addCustomMessageHandler('scene_done', function (message) {",
           "document.addEventListener('milestone', function ({detail: message}) {",nav,fixed=TRUE)

body <- sub("Steps 1 to 4 and Explore calculate the model predictions as you use the page. Step 7",
  "Steps 1 to 4 display model predictions computed in R. Explore recalculates them in your browser. Step 7",body,fixed=TRUE)
body <- sub("calculates accuracy and decision times", "shows accuracy and decision times calculated",body,fixed=TRUE)
body <- sub("The engine of the page is", "Explore uses <code>web/model.js</code>, checked by <code>web/verify.R</code> against",body,fixed=TRUE)
web <- file.path(root,"web")
css <- c(readLines(file.path(web,"site.css")),readLines("www/style.css"))
model <- sub("^export function ", "function ", readLines(file.path(web,"model.js")))
app <- readLines(file.path(web,"app.js"))
stopifnot(grepl("^import .*model.js", app[1]))
# Keep the entire first interaction in one response. Browsers without
# decompression streams can fetch the same payload as plain JSON.
file <- file.path(dest,"inquiry.json")
packed <- jsonlite::base64_enc(memCompress(readBin(file,"raw",file.size(file)), "gzip"))
writeLines(c('<!doctype html><html lang="en"><head><meta charset="utf-8">',
  '<meta name="viewport" content="width=device-width, initial-scale=1">',
  '<title>Thinking with Computational Models</title>',
  '<style>',css,'</style></head><body>',
  '<noscript>Enable JavaScript to work through the questions.</noscript>',
  '<div id="retry" role="alert" hidden>Could not load the questions. <a href="./">Reload the app</a></div>',
  body,'<script type="application/octet-stream" id="payload">',packed,'</script>',
  '<script type="module">',nav,'});',model,app[-1],'</script></body></html>'),
  file.path(dest,"index.html"))
