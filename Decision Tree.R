install.packages("DiagrammeR")

library(DiagrammeR)
grViz("
digraph nutrient_QAQC {

  # --------------------------------------------------
  # GENERAL FIGURE SETTINGS
  # --------------------------------------------------

  graph [
    layout = dot,
    rankdir = TB,
    bgcolor = white,
    nodesep = 0.5,
    ranksep = 0.7,
    pad = 0.3
  ]

  node [
    fontname = Helvetica,
    fontsize = 11,
    color = '#555555',
    penwidth = 1.2,
    margin = 0.18
  ]

  edge [
    fontname = Helvetica,
    fontsize = 10,
    color = '#555555',
    penwidth = 1.1,
    arrowsize = 0.7
  ]


  # ==================================================
  # RAW DATA
  # ==================================================

  raw [
    label = 'Raw Laboratory Data',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#EDEDED',
    fontsize = 13,
    penwidth = 1.5
  ]


  # ==================================================
  # INITIAL RAW-DATA QA/QC
  # ==================================================

  qaqc1 [
    label = '1. Initial Raw Data (QA/QC)',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#D9EAF7',
    fontsize = 12
  ]

  pql [
    label = 'Is The Concentration ≥ PQL?',
    shape = diamond,
    style = 'filled',
    fillcolor = '#F3F3F3'
  ]

  pql_pass [
    label = '≥ PQL\\nRetain reported concentration',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#D9EAD3'
  ]

  pql_fail [
    label = '< PQL\\nReplace with PQL/2',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#F4CCCC'
  ]


  # ==================================================
  # TRIPLICATE OUTLIER QA/QC
  # ==================================================

  qaqc2 [
    label = '2. Triplicate Outlier (QA/QC)',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#D9EAF7',
    fontsize = 12
  ]

  overlap [
    label = 'Does the uncertainty range overlap\\nwith at least one other triplicate?',
    shape = diamond,
    style = 'filled',
    fillcolor = '#F3F3F3'
  ]

  trip_pass [
    label = 'PASS\\nRetain',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#D9EAD3'
  ]

  trip_fail [
    label = 'FAIL\\nRemove',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#F4CCCC'
  ]


  # ==================================================
  # QA/QC-CLEANED DATA
  # ==================================================

  cleaned [
    label = 'QA/QC Cleaned Data',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#EDEDED',
    fontsize = 13,
    penwidth = 1.5
  ]


  # ==================================================
  # ANALYSIS PATHWAYS
  # ==================================================

  degradation [
    label = 'Nutrient Degradation\\nPlots',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#FFF2CC',
    fontsize = 11
  ]

  covariance [
    label = 'Covariance\\nAnalysis',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#FFF2CC',
    fontsize = 11
  ]

  percentage [
    label = 'Percentage Difference\\nGraphs',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#FFF2CC',
    fontsize = 11
  ]


  # ==================================================
  # NUTRIENT DEGRADATION
  # ==================================================

  degradation_rule [
    label = 'No 5×PQL\\nfilter applied',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#F3F3F3'
  ]


  # ==================================================
  # COVARIANCE — 5×PQL
  # ==================================================

  covariance_rule [
    label = 'Are Remaining Concentrations\\n≥5×PQL?',
    shape = diamond,
    style = 'filled',
    fillcolor = '#F3F3F3'
  ]

  covariance_pass [
    label = '≥5×PQL\\nRetain',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#D9EAD3'
  ]

  covariance_fail [
    label = '<5×PQL\\nRemove',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#F4CCCC'
  ]


  # ==================================================
  # PERCENTAGE DIFFERENCE
  # ==================================================

  percentage_mean [
    label = 'Calculate Mean Concentration',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#F3F3F3',
    fontsize = 11
  ]

  percentage_rule [
    label = 'Are Remaining Concentrations\\n≥5×PQL?',
    shape = diamond,
    style = 'filled',
    fillcolor = '#F3F3F3'
  ]

  percentage_pass [
    label = '≥5×PQL\\nPlot Solid line',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#D9EAD3',
    fontsize = 10
  ]

  percentage_fail [
    label = '≥1 Triplicate <5×PQL\\nPlot Dotted line',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#F4CCCC',
    fontsize = 10
  ]

  first_order [
    label = 'First-Order Decay Model',
    shape = box,
    style = 'filled,rounded',
    fillcolor = '#FFF2CC',
    fontsize = 11
  ]


  # ==================================================
  # CONNECT RAW DATA → QA/QC
  # ==================================================

  raw -> qaqc1

  qaqc1 -> pql

  pql -> pql_pass [
    label = 'YES'
  ]

  pql -> pql_fail [
    label = 'NO'
  ]

  pql_pass -> qaqc2
  pql_fail -> qaqc2

  qaqc2 -> overlap

  overlap -> trip_pass [
    label = 'YES'
  ]

  overlap -> trip_fail [
    label = 'NO'
  ]

  trip_pass -> cleaned


  # ==================================================
  # CLEANED DATA → THREE ANALYSES
  # ==================================================

  cleaned -> degradation
  cleaned -> covariance
  cleaned -> percentage


  # ==================================================
  # DEGRADATION PATH
  # ==================================================

  degradation -> degradation_rule


  # ==================================================
  # COVARIANCE PATH
  # ==================================================

  covariance -> covariance_rule

  covariance_rule -> covariance_pass [
    label = 'YES'
  ]

  covariance_rule -> covariance_fail [
    label = 'NO'
  ]


  # ==================================================
  # PERCENTAGE DIFFERENCE PATH
  # ==================================================

  percentage -> percentage_mean

  percentage_mean -> percentage_rule

  percentage_rule -> percentage_pass [
    label = 'YES'
  ]

  percentage_rule -> percentage_fail [
    label = 'NO'
  ]

  percentage_pass -> first_order


  # ==================================================
  # KEEP THE THREE ANALYSIS BRANCHES ALIGNED
  # ==================================================

  { rank = same; degradation; covariance; percentage }

}
")
