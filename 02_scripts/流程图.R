# ============================================================

# Study flow diagram - Clinical Nutrition style, black and white

# Output: vector SVG; optional vector PDF if package "rsvg" is installed

# ============================================================

# Install once if needed:

install.packages(c("DiagrammeR", "DiagrammeRsvg", "rsvg"))

library(DiagrammeR)
library(DiagrammeRsvg)

g <- grViz('
digraph flow {

  graph [
    rankdir = TB,
    splines = ortho,
    nodesep = 0.75,
    ranksep = 0.52,
    bgcolor = "white",
    outputorder = edgesfirst
  ]

  node [
    shape = box,
    style = "rounded,filled",
    fixedsize = false,
    fontname = "Helvetica",
    fontsize = 11.5,
    margin = "0.20,0.10",
    penwidth = 1.05,
    color = "black",
    fontcolor = "black",
    fillcolor = "white"
  ]

  edge [
    color = "black",
    arrowhead = none,
    penwidth = 0.9
  ]

  // Main analytic flow
  M2 [
    label = <<B>UK Biobank imaging sub-cohort</B><BR/>n = 49,790>,
    width = 4.2
  ]

  M3 [
    label = <<B>Eligible after excluding missing covariates</B><BR/>BMI, WC, WHtR, WHR, age, or sex<BR/>n = 47,355>,
    width = 4.2
  ]

  M4 [
    label = <<B>Eligible after excluding insufficient dietary data</B><BR/>n = 47,088>,
    width = 4.2
  ]

  M5 [
    label = <<B>Eligible after excluding out-of-range values</B><BR/>n = 47,071>,
    width = 4.2
  ]

  M6 [
    label = <<B>Final analytic sample</B><BR/>n = 47,071<BR/>Retention rate: 94%>,
    width = 4.2,
    penwidth = 1.35
  ]

  // Exclusion boxes
  E2 [
    label = <Excluded: missing BMI, WC,<BR/>WHtR, WHR, age, or sex<BR/>n = 2,435>,
    width = 2.90,
    fontsize = 10.8
  ]

  E3 [
    label = <Excluded: &lt;5 dietary items<BR/>answered<BR/>n = 267>,
    width = 2.90,
    fontsize = 10.8
  ]

  E4 [
    label = <Excluded: out-of-range<BR/>anthropometry<BR/>n = 17>,
    width = 2.90,
    fontsize = 10.8
  ]

  // Invisible junctions keep side branches aligned and tidy
  j2 [shape = point, width = 0.01, height = 0.01, label = "", color = "black"]
  j3 [shape = point, width = 0.01, height = 0.01, label = "", color = "black"]
  j4 [shape = point, width = 0.01, height = 0.01, label = "", color = "black"]

  M2 -> j2 -> M3 -> j3 -> M4 -> j4 -> M5 -> M6

  j2 -> E2
  j3 -> E3
  j4 -> E4

  { rank = same; j2; E2 }
  { rank = same; j3; E3 }
  { rank = same; j4; E4 }
}
')

g

# ---- Save vector files --------------------------------------------------------

svg_text <- DiagrammeRsvg::export_svg(g)

writeLines(svg_text, "study_flow_clinical_nutrition_bw.svg")

if (requireNamespace("rsvg", quietly = TRUE)) {
  rsvg::rsvg_pdf(charToRaw(svg_text), "study_flow_clinical_nutrition_bw.pdf")
} else {
  message(
    "SVG saved as study_flow_clinical_nutrition_bw.svg. ",
    "Install package 'rsvg' if you also want automatic PDF export."
  )
}