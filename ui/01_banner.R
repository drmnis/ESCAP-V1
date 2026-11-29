# ESCAP: Easy Statistics, Chemometrics and Plotting
# Copyright (c) 2026 Dr. Md. Nahidul Islam, Gazipur Agricultural University.
# UI component: ui_banner

ui_banner <- tagList(
  
  # Header with ESCAP logo + text on left, GAU logo on right
  div(
    style = "display:flex; justify-content:space-between; align-items:center;",
    
    # LEFT: ESCAP logo + text
    div(
      style = "display:flex; align-items:center;",
      img(
        src    = "ESCAP.png",
        height = "80px",
        alt    = "ESCAP: Easy Statistics, Chemometrics and Plotting"
      ),
      div(
        style = "margin-left:10px;",
        tags$h1(
          "Easy Statistics, Chemometrics and Plotting",
          style = "font-size:40px; font-weight:normal; color:#003366; margin:0;"
        )
      )
    ),
    
    # RIGHT: GAU logo
    div(
      img(
        src    = "gau_logo.png",
        height = "90px",
        alt    = "Gazipur Agricultural University"
      )
    )
  ),
  
  
  tags$hr(),
  HTML(
    "<p>Thank you for using ESCAP. A journal article describing ESCAP is in preparation, and its full citation will be shown here once it is published.<br/>
Until then, please cite the software as: Islam, M. N. (2026). <i>ESCAP: Easy Statistics, Chemometrics and Plotting</i> (Version 1.0.0) [Computer software]. Zenodo.
<a href='https://doi.org/10.5281/zenodo.24559025' target='_blank'>https://doi.org/10.5281/zenodo.24559025</a></p>"
  ),
  tags$hr(),
  strong("Data files: .csv, .txt, .tsv, .xls or .xlsx (first row = column names)."),
  tags$br()
)
