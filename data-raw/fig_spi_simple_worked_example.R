# Draw man/figures/spi-simple-worked-example.png, the three-panel worked
# simple SPI calculation for District A.
# Run: Rscript --no-init-file data-raw/fig_spi_simple_worked_example.R

## ---------------------------------------------------------------------------##
# Setup and parameters ---------------------------------------------------------
## ---------------------------------------------------------------------------##

out_path <- here::here("man", "figures", "spi-simple-worked-example.png")

# optional arguments: font family, highlight colour and output path, for
# restyled copies; with no arguments the package figure is drawn
run_args <- commandArgs(trailingOnly = TRUE)
font_family <- if (length(run_args) >= 1) run_args[[1]] else "Source Sans 3"
blue <- if (length(run_args) >= 2) run_args[[2]] else "#1D4476"
if (length(run_args) >= 3) out_path <- run_args[[3]]

font_stack <- glue::glue("'{font_family}', Helvetica, Arial, sans-serif")

# the original figure is 2000 x 899 px; it is drawn at half size and zoom 2
out_width_px <- 2000L
out_height_px <- 899L
zoom <- 2

assess_year <- 2026L
history <- tibble::tibble(
  year = 2022:2025,
  cases = c(8, 10, 9, 11),
  population = c(100000, 105000, 110000, 115000)
)
current_population <- 120000
current_cases <- 6
axis_max <- 2

ink <- "#151515"

## ---------------------------------------------------------------------------##
# Calculate the worked numbers -------------------------------------------------
## ---------------------------------------------------------------------------##

history_cases <- sum(history$cases)
history_pop <- sum(history$population)
history_rate <- history_cases / history_pop * 1e5
expected <- current_population * history_cases / history_pop
spi_value <- current_cases / expected
shortfall_pct <- round(100 * (1 - spi_value))

# values are kept at full precision and rounded only here, for display
fmt <- function(x, d = 2) {
  formatC(x, format = "f", digits = d, big.mark = ",")
}

year_span <- glue::glue("{min(history$year)}–{max(history$year)}")

frac <- function(num, den) {
  glue::glue(
    '<span class="frac"><span class="num">{num}</span>',
    '<span class="den">{den}</span></span>'
  )
}

## ---------------------------------------------------------------------------##
# Build the number line --------------------------------------------------------
## ---------------------------------------------------------------------------##

x0 <- 22
x1 <- 290
xpos <- function(v) x0 + (x1 - x0) * v / axis_max
line_y <- 62
x_spi <- xpos(spi_value)
x_one <- xpos(1)

svg_line <- function(xa, ya, xb, yb) {
  glue::glue(
    '<line x1="{xa}" y1="{ya}" x2="{xb}" y2="{yb}" stroke="#333" ',
    'stroke-width="1.2"/>'
  )
}

svg_text <- function(x, y, label, anchor = "middle") {
  glue::glue('<text x="{x}" y="{y}" text-anchor="{anchor}">{label}</text>')
}

number_line <- paste0(
  '<svg width="312" height="160" viewBox="0 0 312 160" ',
  'xmlns="http://www.w3.org/2000/svg" font-family="', font_stack, '" ',
  'font-size="14" fill="', ink, '">',
  svg_text(x_spi + 8, line_y - 34, "District A", "end"),
  svg_text(x_spi + 8, line_y - 17, fmt(spi_value), "end"),
  svg_text(x_one - 8, line_y - 34, "Expected level", "start"),
  svg_text(x_one - 8, line_y - 17, fmt(1), "start"),
  svg_line(x0, line_y, x1, line_y),
  svg_line(x0, line_y - 7, x0, line_y + 7),
  svg_line(x1, line_y - 7, x1, line_y + 7),
  svg_line(x_spi, line_y - 12, x_spi, line_y),
  svg_line(x_one, line_y - 12, x_one, line_y),
  '<circle cx="', x_spi, '" cy="', line_y, '" r="6" fill="', blue, '"/>',
  '<circle cx="', x_one, '" cy="', line_y, '" r="5.5" fill="#fff" ',
  'stroke="#333" stroke-width="1.2"/>',
  svg_text(x0, line_y + 26, "0"),
  svg_text(x_one, line_y + 26, "1"),
  svg_text(x1, line_y + 26, "2"),
  svg_text((x0 + x_one) / 2, line_y + 54, "Below historical"),
  svg_text((x0 + x_one) / 2, line_y + 72, "expectation"),
  svg_text((x_one + x1) / 2, line_y + 54, "Above historical"),
  svg_text((x_one + x1) / 2, line_y + 72, "expectation"),
  "</svg>"
)

## ---------------------------------------------------------------------------##
# Build the page ---------------------------------------------------------------
## ---------------------------------------------------------------------------##

history_rows <- glue::glue(
  "<tr><td>{history$year}</td><td>{history$cases}</td>",
  "<td>{fmt(history$population, 0)}</td></tr>"
) |>
  paste(collapse = "")

css <- paste0(
  "* { box-sizing: border-box; }",
  "body { margin: 0; background: #fff; color: ", ink, ";",
  " font-family: ", font_stack, "; font-size: 14px;",
  " line-height: 1.32; }",
  ".fig { display: flex; width: 1000px; height: 450px;",
  " padding: 12px 16px 10px 20px; }",
  ".panel { flex: 1 1 0; min-width: 0; padding: 0 18px 0 0; }",
  ".rule { width: 1px; background: #d8d8d8; margin: 0 20px 0 0; }",
  "h2 { font-size: 17px; margin: 0; line-height: 1.25; }",
  ".sub { color: #555; margin: 3px 0 18px 0; }",
  "h3 { font-size: 14px; margin: 0 0 4px 0; }",
  "p { margin: 0 0 6px 0; }",
  ".note { color: #555; }",
  ".block { margin-bottom: 22px; }",
  "table { border-collapse: collapse; width: 260px; margin-bottom: 22px; }",
  "th, td { border: 1px solid #d8d8d8; text-align: center;",
  " padding: 4px 6px; height: 27px; }",
  "th { background: #f2f2f2; font-weight: normal; }",
  "tr.total td { background: #f2f2f2; font-weight: bold; }",
  ".res { color: ", blue, "; font-weight: bold; font-size: 22px; }",
  ".big { font-weight: bold; font-size: 22px; }",
  ".eq { display: flex; align-items: center; gap: 8px;",
  " margin: 6px 0 0 0; white-space: nowrap; }",
  ".frac { display: inline-flex; flex-direction: column;",
  " text-align: center; }",
  ".frac .num { border-bottom: 1px solid ", ink, "; padding: 0 4px 2px; }",
  ".frac .den { padding: 2px 4px 0; }",
  ".stack { display: inline-flex; flex-direction: column;",
  " align-items: flex-start; }",
  ".unit { color: #555; font-size: 12px; margin-top: 1px; }"
)

panel_a <- glue::glue(
  '<div class="panel">',
  "<h2>A. Historical reporting</h2>",
  '<p class="sub">Hypothetical District A, {year_span}</p>',
  "<table><tr><th>Year</th><th>Cases</th><th>Under-15 population</th></tr>",
  "{history_rows}",
  '<tr class="total"><td>Total</td><td>{history_cases}</td>',
  "<td>{fmt(history_pop, 0)}</td></tr></table>",
  "<h3>Historical NPAFP rate</h3>",
  '<div class="eq">{frac(history_cases, fmt(history_pop, 0))}',
  "<span>× {fmt(1e5, 0)}</span><span>≈</span>",
  '<span class="stack" style="margin-top:16px">',
  '<span class="res">{fmt(history_rate)}</span>',
  '<span class="unit">per {fmt(1e5, 0)}</span></span></div>',
  "</div>"
)

panel_b <- glue::glue(
  '<div class="panel">',
  "<h2>B. Expected and reported cases</h2>",
  '<p class="sub">Assessment year: {assess_year}</p>',
  '<div class="block"><h3>Under-15 population in {assess_year}</h3>',
  '<span class="big">{fmt(current_population, 0)}</span></div>',
  '<div class="block"><h3>Expected cases</h3>',
  '<p class="note">Apply the historical rate to the current population.</p>',
  '<div class="eq">{frac(history_cases, fmt(history_pop, 0))}',
  "<span>× {fmt(current_population, 0)}</span><span>≈</span>",
  '<span class="res">{fmt(expected)}</span></div></div>',
  '<div class="block"><h3>Reported cases</h3>',
  '<span class="big">{current_cases}</span>',
  '<p class="note">NPAFP cases reported in {assess_year}</p></div>',
  "</div>"
)

panel_c <- glue::glue(
  '<div class="panel">',
  "<h2>C. Calculating the SPI</h2>",
  '<p class="sub">Reported cases relative to expectations</p>',
  '<div class="eq">SPI <span>=</span>{frac("Reported", "Expected")}</div>',
  '<div class="eq" style="margin-top:12px">SPI <span>=</span>',
  "{frac(current_cases, fmt(expected))}<span>≈</span>",
  '<span class="res">{fmt(spi_value)}</span></div>',
  '<p style="margin-top:16px"><b>{shortfall_pct}% fewer cases</b> than ',
  "historically expected.</p>",
  '<div style="margin: 18px 0 0 -6px">{number_line}</div>',
  "</div>"
)

divider <- '<div class="rule"></div>'

page <- glue::glue(
  '<html><head><meta charset="utf-8"><style>{css}</style></head><body>',
  '<div class="fig">{panel_a}{divider}{panel_b}{divider}{panel_c}</div>',
  "</body></html>"
)

## ---------------------------------------------------------------------------##
# Render and save --------------------------------------------------------------
## ---------------------------------------------------------------------------##

html_path <- tempfile(fileext = ".html")
writeLines(page, html_path, useBytes = TRUE)

shot_path <- tempfile(fileext = ".png")
webshot2::webshot(
  paste0("file://", html_path),
  file = shot_path,
  vwidth = out_width_px / zoom,
  vheight = ceiling(out_height_px / zoom),
  zoom = zoom,
  quiet = TRUE
)

shot_path |>
  magick::image_read() |>
  magick::image_crop(glue::glue("{out_width_px}x{out_height_px}+0+0")) |>
  magick::image_write(out_path, format = "png")

cli::cli_alert_success("Wrote {.path {out_path}}")
