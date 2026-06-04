## R version 4.5.2
## Table 3 — Spatial hierarchy of the National Geostatistical Framework (MGN)
##           and microdata linkage availability by census wave

#==: 1. Prepare latex :==##

## setup: sidewaystable with threeparttable, 6 columns (Level, Unit, MGN code, 2005, 2018, Notes)
tbl    <- "\\begin{sidewaystable}"
tbl[2] <- "\\centering \\footnotesize \\renewcommand{\\arraystretch}{0.95} \\setlength{\\extrarowheight}{4pt}"
tbl[3] <- "\\begin{threeparttable}"
tbl[4] <- "\\caption{Spatial hierarchy of the National Geostatistical Framework (MGN) and microdata linkage availability by census wave}"
tbl[5] <- "\\label{tab:mgn_hierarchy}"
tbl[6] <- "\\begin{tabular}{C{1.2cm} L{3.2cm} L{3.8cm} C{1.3cm} C{1.3cm} L{12.5cm}}"
tbl[7] <- "\\toprule"
tbl[8] <- "\\textbf{Level} & \\textbf{Geographic unit} & \\textbf{MGN code field} & \\textbf{2005}\\tnote{a} & \\textbf{2018}\\tnote{a} & \\textbf{Notes} \\\\"
tbl[9] <- "\\midrule"

## Shared levels (gray) — common to all areas
tbl <- append(tbl, "\\rowcolor{sharedgray}")
tbl <- append(tbl, "1 & \\textbf{Department} & \\texttt{DPTO\\_CCDGO} (2 dig.) & $\\checkmark$ & $\\checkmark$ & 32 departments + 1 capital district \\\\")

tbl <- append(tbl, "\\rowcolor{sharedgray}")
tbl <- append(tbl, "2 & \\textbf{Municipality} & \\texttt{MPIO\\_CCDGO} (5 dig.) & $\\checkmark$ & $\\checkmark$ & 1{,}101 municipalities + 20 non-municipalized areas \\\\")

tbl <- append(tbl, "\\rowcolor{sharedgray}")
tbl <- append(tbl, "3 & \\textbf{Class} & \\texttt{CLAS\\_CCDGO} (1 dig.) & $\\checkmark$ & $\\checkmark$ & 1~=~municipal head town;\\quad 2~=~rural locality;\\quad 3~=~dispersed rural \\\\")

## urban branch subheader
tbl <- append(tbl, "\\midrule")
tbl <- append(tbl, "\\multicolumn{6}{l}{\\itshape\\small\\textcolor{blue!60!black}{Urban branch (municipal head town and rural locality)}} \\\\")
tbl <- append(tbl, "\\midrule")

## urban levels (blue)
tbl <- append(tbl, "\\rowcolor{urbanblue}")
tbl <- append(tbl, "4a & \\textbf{Urban section} & \\texttt{SECC\\_CCDGO} (2 dig.) & $\\checkmark$ & $\\checkmark$ & Sub-division of the urban sector \\\\")

tbl <- append(tbl, "\\rowcolor{urbanblue}")
tbl <- append(tbl, "5a & \\textbf{Urban sector} & \\texttt{SECT\\_CCDGO} (3 dig.) & $\\checkmark$ & $\\checkmark$ & Groups of adjacent city blocks \\\\")

tbl <- append(tbl, "\\rowcolor{urbanblue}")
tbl <- append(tbl, "6a & \\textbf{Census block} & \\texttt{MANZ\\_CCDGO} (3 dig.) & $\\checkmark$ & $\\checkmark$ & \\textbf{Finest urban unit.\\tnote{b}}\\quad Microdata linkable at this level in both census waves \\\\")

## rural locality (green)
tbl <- append(tbl, "\\rowcolor{cpgreen}")
tbl <- append(tbl, "6b & \\textbf{Rural locality} & \\texttt{CPO\\_CCDGO} (3 dig.) & $\\checkmark$ & $\\checkmark$ & Non-dispersed rural locality.\\tnote{c}\\quad Linked to the urban cartographic branch in this dataset \\\\")

## rural branch subheader
tbl <- append(tbl, "\\midrule")
tbl <- append(tbl, "\\multicolumn{6}{l}{\\itshape\\small\\textcolor{orange!80!black}{Rural branch (dispersed rural area)}} \\\\")
tbl <- append(tbl, "\\midrule")

## rural 2005 (light orange)
tbl <- append(tbl, "\\rowcolor{ruraltan}")
tbl <- append(tbl, "4b & \\textbf{Rural sector} & \\texttt{SETR\\_CCDGO} (3 dig.) & $\\checkmark$ & $\\checkmark$ & $\\sim$100~km$^2$ average area. \\textbf{Finest rural unit available in 2005 microdata.} \\\\")

## rural 2018 only (dark orange)
tbl <- append(tbl, "\\rowcolor{rural2018}")
tbl <- append(tbl, "5b & \\textbf{Rural section} & \\texttt{SECC\\_CCDGO} (2 dig.) & --- & $\\checkmark$ & $\\sim$20~km$^2$ average area. \\textbf{Only available in CNPV~2018 microdata.\\tnote{d}}\\quad Enables finer rural disaggregation for election cycles 2014, 2018, and 2022 \\\\")

## close tabular
tbl <- append(tbl, "\\bottomrule")
tbl <- append(tbl, "\\end{tabular}")

## table notes
tbl <- append(tbl, "\\begin{tablenotes}[flushleft]")
tbl <- append(tbl, "\\footnotesize")
tbl <- append(tbl, "\\item[\\textit{Colors}]\\, \\colorbox{sharedgray}{\\strut\\,Gray\\,}: levels common to all areas.\\quad \\colorbox{urbanblue}{\\strut\\,Blue\\,}: urban-only levels.\\quad \\colorbox{cpgreen}{\\strut\\,Green\\,}: rural locality.\\quad \\colorbox{ruraltan}{\\strut\\,Orange\\,}: rural levels (both census waves).\\quad \\colorbox{rural2018}{\\strut\\,Dark orange\\,}: rural level, CNPV~2018 only.")
tbl <- append(tbl, "\\item[a] $\\checkmark$~=~identifier released in the census microdata and linkable to an MGN cartographic polygon at that level; ---~=~identifier not released in that census wave.")
tbl <- append(tbl, "\\item[b] The census block is the smallest geographic unit defined by DANE for urban areas and rural localities.")
tbl <- append(tbl, "\\item[c] Rural localities are concentrations of at least 20 contiguous dwellings located outside municipal head towns.")
tbl <- append(tbl, "\\item[d] The rural section identifier was not released in the 2005 General Census microdata; the finest available rural unit for that wave is the rural sector (level~4b).")
tbl <- append(tbl, "\\end{tablenotes}")

## close environments
tbl <- append(tbl, "\\end{threeparttable}")
tbl <- append(tbl, "\\end{sidewaystable}")

## export
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)
writeLines(tbl, "output/tables/Table_3.tex")
