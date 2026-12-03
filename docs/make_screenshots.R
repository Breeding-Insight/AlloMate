# Screenshots for the AlloMate user guide
#
# Opens the app in a headless Chrome (shinytest2), loads the example files
# (inst/extdata), runs the analysis and saves the screenshots in docs/images.
# Run from the package root, after data-raw/make_example_data.R:
#
#   source("docs/make_screenshots.R")
#
# Needs shinytest2 (install.packages("shinytest2")), Google Chrome or Chromium,
# and the packages the app uses. If a step fails, the app log is printed to help
# find the problem.
#
# This script follows the one of the Familia guide. It was written without
# running the app: check the first run and adjust the selectors if one fails.

#### settings ####
img_dir <- file.path("docs", "images")
ex_dir  <- file.path("inst", "extdata")
win_w   <- 1600     # browser window (px)
win_h   <- 1000
mod     <- "allomate_1"   # id of the Mate Allocation module in app_ui.R

if (!file.exists("app.R"))
  stop("Run this script from the AlloMate package root.")
if (!file.exists(file.path(ex_dir, "example_pedigree.txt")))
  stop("Example files not found: run source(\"data-raw/make_example_data.R\") first.")
if (!requireNamespace("shinytest2", quietly = TRUE))
  stop("Install shinytest2 first: install.packages(\"shinytest2\")")
dir.create(img_dir, showWarnings = FALSE)

#### helpers ####

ex  <- function(f) normalizePath(file.path(ex_dir, f), mustWork = TRUE)
id  <- function(x) paste0(mod, "-", x)

# Wait until the app has been idle for half a second
idle <- function(app, timeout = 60 * 1000) {
  app$wait_for_idle(duration = 500, timeout = timeout)
}

# Run JavaScript in the page and give it time to redraw
js <- function(app, code, wait = 0.5) {
  app$run_js(code)
  Sys.sleep(wait)
}

# Page style for the screenshots. Headless Chrome can freeze CSS transitions
# half way, so they are turned off, and the usual desktop layout is pinned
# (sidebar 250 px running down the whole page, content to its right).
shot_css <- paste0(
  "*, *::before, *::after { transition: none !important; animation: none !important; }",
  ".main-sidebar { margin-left: 0 !important; width: 250px !important; }",
  ".wrapper { position: relative !important; }",
  ".layout-fixed .main-sidebar { position: absolute !important; top: 0 !important;",
  " bottom: 0 !important; height: auto !important; }",
  ".content-wrapper, .main-header, .main-footer { margin-left: 250px !important; }",
  ".nav-sidebar .nav-link p { opacity: 1 !important; visibility: visible !important; }"
)

# Save a screenshot in docs/images; selector "html" is the whole page. The mouse
# is moved to the top of the page, away from the sidebar and the tables.
shot <- function(app, file, selector = "html") {
  app$get_chromote_session()$Input$dispatchMouseEvent(type = "mouseMoved",
                                                      x = win_w / 2, y = 15)
  js(app, sprintf("
    document.body.classList.remove('sidebar-collapse', 'sidebar-closed', 'sidebar-open');
    if (!document.getElementById('shot-style')) {
      var s = document.createElement('style');
      s.id = 'shot-style';
      s.textContent = '%s';
      document.head.appendChild(s);
    }", shot_css), wait = 0.8)
  path <- file.path(img_dir, file)
  if (file.exists(path)) unlink(path)   # shinytest2 does not overwrite
  app$get_screenshot(path, selector = selector, delay = 1)
  message("  saved ", path)
}

# Mark the box (card) that holds an element, so it can be used as a selector
mark_card <- function(app, el_id, class = "shot-target") {
  js(app, sprintf(
    "document.querySelectorAll('.%s').forEach(function(e) { e.classList.remove('%s'); });
     document.getElementById('%s').closest('.card').classList.add('%s');",
    class, class, el_id, class), wait = 0.3)
  paste0(".", class)
}

# Open a tab from the sidebar menu (bs4Dash links carry the tabName in data-value)
open_tab <- function(app, tab) {
  app$click(selector = sprintf(".main-sidebar a[data-value='%s']", tab))
  Sys.sleep(1)
  idle(app)
}

# Open a collapsed box of the module, e.g. the AlloMate Results box
expand_box <- function(app, box_id) {
  js(app, sprintf(
    "var c = document.getElementById('%s');
     if (c && c.classList.contains('collapsed-card'))
       c.querySelector('[data-card-widget=\"collapse\"]').click();", id(box_id)), wait = 1)
  idle(app)
}

# Maximize a box of the module, or restore it when it is maximized
toggle_maximize <- function(app, box_id) {
  js(app, sprintf(
    "document.getElementById('%s').querySelector('[data-card-widget=\"maximize\"]').click();",
    id(box_id)), wait = 1.5)
  idle(app)
}

# Open a tab of the results box, e.g. "Kinship and EBV"
open_results_tab <- function(app, label) {
  app$click(selector = sprintf("#%s a[data-value='%s']", id("main_tabs"), label))
  Sys.sleep(1)
  idle(app)
}

# Upload an example file to a fileInput and wait for "Upload complete"
upload <- function(app, input_id, file) {
  bar <- sprintf("document.querySelector('#%s_progress .progress-bar')", input_id)
  js(app, sprintf("var b = %s; if (b) b.textContent = '';", bar), wait = 0.2)
  do.call(app$upload_file, c(stats::setNames(list(ex(file)), input_id), wait_ = FALSE))
  app$wait_for_js(sprintf("(%s || {textContent: ''}).textContent.indexOf('complete') >= 0", bar),
                  timeout = 30 * 1000)
  idle(app)
}

# Set an input value (no output has to change)
set_input <- function(app, input_id, value) {
  do.call(app$set_inputs, c(stats::setNames(list(value), input_id), wait_ = FALSE))
  Sys.sleep(0.5)
  idle(app)
}

# Wait until the title of the progress bar contains `ok`, or stop when it
# reports a failure or the app opens an error window
wait_progress <- function(app, ok, fail = "Failed", timeout = 2 * 60 * 1000) {
  get_text  <- sprintf("(document.getElementById('%s') || {textContent: ''}).textContent",
                       id("pb_allomate-title"))
  get_modal <- "(document.querySelector('.modal.show .modal-content') || {innerText: ''}).innerText"
  app$wait_for_js(sprintf("/%s|%s/.test(%s) || %s.length > 0", ok, fail, get_text, get_modal),
                  timeout = timeout)
  modal <- app$get_js(get_modal)
  if (nzchar(modal)) stop("The app opened an error window: ", gsub("\\s+", " ", modal), call. = FALSE)
  status <- app$get_js(get_text)
  if (grepl(fail, status)) stop("The progress bar reports: ", status, call. = FALSE)
  Sys.sleep(1)
  idle(app, timeout)
}

#### screenshots ####
make_screenshots <- function() {
  # Start the app from app.R (it loads this package with pkgload)
  new_args <- list(app_dir = ".", name = "allomate_guide", width = win_w, height = win_h,
                   load_timeout = 2 * 60 * 1000, timeout = 60 * 1000, seed = 123)
  if ("options" %in% names(formals(shinytest2::AppDriver$public_methods$initialize)))
    new_args$options <- list(shiny.autoload.r = FALSE)
  app <- do.call(shinytest2::AppDriver$new, new_args)
  on.exit(app$stop(), add = TRUE)

  tryCatch({
    message("Home")
    Sys.sleep(2)
    idle(app)
    shot(app, "01_home.png")

    #### Mate Allocation ####
    message("Mate Allocation: candidates and pedigree")
    open_tab(app, "allomate")
    upload(app, id("candidate_file"), "example_candidates.txt")   # candidates first
    upload(app, id("pedigree_file"),  "example_pedigree.txt")
    wait_progress(app, "Kinship matrix ready")
    shot(app, "02_candidates_pedigree.png")
    expand_box(app, "results_box")   # the results box starts collapsed
    open_results_tab(app, "Kinship and EBV")
    shot(app, "03_kinship_table.png")

    message("Mate Allocation: traits")
    # Adding a trait draws the trait boxes again, so add it before the uploads
    app$click(input = id("add_trait"), wait_ = FALSE)
    Sys.sleep(1)
    idle(app)
    upload(app, id("trait_file_1"), "example_ebv_yield.txt")
    upload(app, id("trait_file_2"), "example_ebv_quality.txt")
    set_input(app, id("trait_weight_1"), 0.6)
    set_input(app, id("trait_weight_2"), 0.4)
    set_input(app, id("thresh"), 0.1)
    wait_progress(app, "EBV matrix ready")
    shot(app, "04_traits.png", mark_card(app, id("trait_file_1")))   # the Inputs box
    shot(app, "05_kinship_ebv.png")

    message("Mate Allocation: Optimum Contribution Selection")
    set_input(app, id("inbreeding_rate"), 0.05)
    set_input(app, id("num_offspring"), 100)
    shot(app, "06_ocs_inputs.png", mark_card(app, id("run_ocs_btn")))   # the Inputs box
    app$click(input = id("run_ocs_btn"), wait_ = FALSE)
    wait_progress(app, "Finished", timeout = 5 * 60 * 1000)
    toggle_maximize(app, "results_box")   # quartiles on top, OCS and mating plan side by side
    js(app, "document.querySelectorAll('.shiny-notification').forEach(function(n) { n.remove(); });")
    shot(app, "07_ocs_results.png", paste0("#", id("results_box")))
    toggle_maximize(app, "results_box")
    shot(app, "08_status_download.png", mark_card(app, id("dynamic_guide")))   # the Getting Started box

    #### Help window ####
    app$click(input = id("help_btn"), wait_ = FALSE)
    Sys.sleep(1.5)
    # open the first panels and cut the window to the height of the browser window
    js(app, "document.querySelectorAll('.modal.show .modal-body').forEach(function(b) {
               b.style.maxHeight = '760px'; b.style.overflow = 'hidden'; });")
    shot(app, "09_help_modal.png", ".modal.show .modal-content")
    js(app, "$('.modal').modal('hide');", wait = 1)
  }, error = function(e) {
    message("\nScreenshots stopped: ", conditionMessage(e), "\nApp log:")
    print(app$get_logs())
    stop(e)
  })

  message("\nDone. Screenshots are in ", img_dir)
  invisible(TRUE)
}

make_screenshots()
