// IEEE conference-style layout for the final report, modelled on the course
// sample "140_141_Reports.pdf" (two columns, Times, Roman-numbered sections).
#let ieee(
  title: none,
  authors: (),
  doc,
) = {
  set document(title: title)
  set text(font: ("Times New Roman", "Libertinus Serif"), size: 10pt, lang: "en")
  set par(justify: true, leading: 0.5em, spacing: 0.5em, first-line-indent: 1em)
  set columns(gutter: 0.25in)

  // Section headings: "I. SECTION", "A. Subsection", "1) Sub-subsection"
  set heading(numbering: (..n) => {
    let p = n.pos()
    if p.len() == 1 { numbering("I.", p.at(0)) }
    else if p.len() == 2 { numbering("A.", p.at(1)) }
    else { numbering("1)", p.at(2)) }
  })
  show heading: it => {
    let num = if it.numbering != none { counter(heading).display(it.numbering) }
    set text(size: 10pt, weight: "regular")
    if it.level == 1 {
      block(above: 1.3em, below: 0.8em, width: 100%, sticky: true,
        align(center, smallcaps[#if num != none [#num#h(0.5em)]#it.body]))
    } else {
      block(above: 1em, below: 0.6em, sticky: true,
        emph[#if num != none [#num#h(0.4em)]#it.body])
    }
  }

  // Captions: tables are headed "TABLE I" above, figures "Fig. 1." below
  show figure.where(kind: "quarto-float-tbl"): set figure(numbering: "I")
  show figure.caption: set text(size: 8pt)
  show figure.caption: it => context {
    if it.kind == "quarto-float-tbl" {
      align(center)[TABLE #it.counter.display(it.numbering) \ #smallcaps(it.body)]
    } else {
      align(left)[Fig. #it.counter.display(it.numbering). #h(0.3em) #it.body]
    }
  }
  show figure: set block(above: 1em, below: 1em)

  set table(inset: (x: 3.5pt, y: 2.5pt), stroke: (x, y) => (
    top: if y == 0 { 0.8pt } else if y == 1 { 0.5pt } else { 0pt },
  ))
  show table: set text(size: 8pt)
  show table: set par(justify: false)
  show table: it => block(stroke: (bottom: 0.8pt), inset: (bottom: 1pt), it)

  show raw.where(block: true): set text(size: 7pt)
  show raw.where(block: true): set par(justify: false, first-line-indent: 0pt)
  set list(indent: 0.5em)

  // Title and authors span both columns
  place(top, float: true, scope: "parent", clearance: 1.5em, block(width: 100%)[
    #set par(first-line-indent: 0pt, justify: false)
    #align(center)[
      #text(size: 22pt)[#title]
      #v(0.6em)
      #grid(columns: (1fr, 1fr, 1fr), row-gutter: 0.9em,
        ..authors.map(a => text(size: 11pt)[#a]))
      #v(0.4em)
      #text(size: 10pt, style: "italic")[Stats 140XP Final Project]
    ]
  ])

  doc
}
