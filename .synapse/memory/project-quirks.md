# Project Quirks & Architectural Lessons

## 1. shiny.gosling Track Data Construction
* **Issue:** Passing an R data frame as the first positional argument into `shiny.gosling::track_data(df, type = "json")` assigns `df` to `url = df`, serializing to `"data": { "url": [...], "type": "json" }` instead of `"values"`. Additionally, Gosling requires `chromosomeField`, not `chromosome`.
* **Symptom:** HiGlass fails to initialize the track data provider and throws `unknown track type: gosling-track`.
* **Rule:** Always use explicit named arguments:
  ```r
  shiny.gosling::track_data(
    type = "json",
    values = df,
    chromosomeField = "chromosome",
    genomicFields = c("start", "end")
  )
  ```
* **HTML Head Hygiene:** Never invoke `shiny.gosling::use_gosling()` inside `shiny::tags$head()`, as it outputs a React container `<div>` that terminates the `<head>` element prematurely.

## 2. bslib Card Dropdown Clipping
* **Issue:** `.bslib-card` and `.bslib-card .card-body` define `overflow: auto;`, clipping floating select menus (Selectize) when cards have compact vertical heights.
* **Solution:** 
  1. Specify `options = list(dropdownParent = "body")` on `selectizeInput()` so the dropdown attaches directly to `document.body`.
  2. Enforce `overflow: visible !important;` on `.card`, `.bslib-card`, and `.card-body` in CSS.

## 3. DataTables JS 0-Based Column Targeting
* **Issue:** `columnDefs = list(list(targets = c(...)))` uses 0-based indexing in JavaScript. In an N-column table, index N is out of bounds and crashes client-side table initialization.
* **Empty State:** Rather than returning `NULL` when data is empty (which stalls the loader), return an empty `data.frame` inside `DT::datatable()` so the table shell renders cleanly.
