// Style of the scenario comparison report, loaded before the document by
// scenario_report.qmd (include-in-header).

// Credit in the footer of each page; set to false to remove it.
#let show-credit = true

#let accent = rgb("#1f4e6b")
#let muted = luma(110)

#set page(
  header: context {
    if counter(page).get().first() > 1 {
      set text(size: 8pt, fill: muted)
      [SAV scenario comparison]
      v(-0.4em)
      line(length: 100%, stroke: 0.4pt + luma(200))
    }
  },
  footer: context {
    set text(size: 8pt, fill: muted)
    if show-credit [Developed by inSileco]
    h(1fr)
    [Page #counter(page).display() of #counter(page).final().first()]
  },
)

#show heading: set text(fill: accent)
#show heading.where(level: 2): it => block(above: 1.6em, below: 0.8em, it)

#set table(
  inset: (x: 6pt, y: 5pt),
  stroke: (x, y) => if y == 0 { (bottom: 0.8pt + luma(80)) } else { (bottom: 0.3pt + luma(215)) },
  fill: (x, y) => if y > 0 and calc.even(y) { luma(246) },
)
#show table.cell.where(y: 0): set text(weight: "semibold")
#show table: set text(size: 9pt)
