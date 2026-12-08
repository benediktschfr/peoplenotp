# volcano plot specifications

    Code
      cat_spec("volcano")
    Output
      == volcano (default palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Signed Certainty
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleContinuous): -100% | 0% | 100%
      layer 1 Rect: 2 rows, colors grey70, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Errorbar: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #C9D892 #DF7476 #E0DF99 #E9E29C #EA9474 #EADE99 #ECD290 #EEB97D, alpha 0.5
      layer 4 Point: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #C9D892 #DF7476 #E0DF99 #E9E29C #EA9474 #EADE99 #ECD290 #EEB97D, alpha 1

---

    Code
      cat_spec("volcano_no_interval")
    Output
      == volcano_no_interval (default palette) ==
      label x: « Deterioration            Improvement »
      Posterior Median
      label y: Directed Clinical Certainty
      label colour: Signed Certainty
      facet: FacetNull
      x range: -27.500 to 27.500
      y range: -0.060 to 1.060
      x labels: -20 | -10 | 0 | 10 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleContinuous): -100% | 0% | 100%
      layer 1 Rect: 1 rows, colors grey70, alpha 0.2
      layer 2 Vline: 1 rows, colors black
      layer 3 Point: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #CBD993 #D05A7E #D25D7D #D96A79 #E78371 #E9E09A #EDA977 #EDCA8A, alpha 1

---

    Code
      cat_spec("volcano_tiers")
    Output
      == volcano_tiers (default palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Evidence Tier
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleDiscrete): Undecided | Practically Equivalent (>97.5% ROPE)
      layer 1 Rect: 2 rows, colors grey70, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Errorbar: 12 rows, colors #CF597E #EB8D71, alpha 0.5
      layer 4 Point: 12 rows, colors #CF597E #EB8D71, alpha 1

---

    Code
      cat_spec("volcano_probability")
    Output
      == volcano_probability (default palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: % Improvement
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Rect: 2 rows, colors grey70, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Errorbar: 12 rows, colors #1C9B8F #38B085 #B2D28C #CF597E #D05B7E #D5647B #E57E73 #EEBA7D, alpha 0.5
      layer 4 Point: 12 rows, colors #1C9B8F #38B085 #B2D28C #CF597E #D05B7E #D5647B #E57E73 #EEBA7D, alpha 1

---

    Code
      cat_spec("volcano_summary")
    Output
      == volcano_summary (default palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Signed Certainty
      label fill: Clinical change
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleContinuous): -100% | 0% | 100%
      scale fill (ScaleDiscrete): Improvement | Deterioration
      layer 1 Rect: 2 rows, colors grey70, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Errorbar: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #C9D892 #DF7476 #E0DF99 #E9E29C #EA9474 #EADE99 #ECD290 #EEB97D, alpha 0.5
      layer 4 Point: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #C9D892 #DF7476 #E0DF99 #E9E29C #EA9474 #EADE99 #ECD290 #EEB97D, alpha 1
      layer 5 RopeSummary: 4 rows, colors #009392 #CF597E

---

    Code
      cat_spec("volcano_long_labels")
    Output
      == volcano_long_labels (default palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Signed Certainty
      label fill: Clinical change
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 50% | 100%
      scale colour (ScaleContinuous): -100% | 0% | 100%
      scale fill (ScaleDiscrete): Improvement | Deterioration
      layer 1 Rect: 4 rows, colors grey70, alpha 0.2
      layer 2 Vline: 4 rows, colors black
      layer 3 Errorbar: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #C9D892 #DF7476 #E0DF99 #E9E29C #EA9474 #EADE99 #ECD290 #EEB97D, alpha 0.5
      layer 4 Point: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #C9D892 #DF7476 #E0DF99 #E9E29C #EA9474 #EADE99 #ECD290 #EEB97D, alpha 1
      layer 5 RopeSummary: 8 rows, colors #009392 #CF597E

---

    Code
      cat_spec("volcano_higher_is_better")
    Output
      == volcano_higher_is_better (default palette) ==
      label x: « Deterioration            Improvement »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Signed Certainty
      facet: FacetNull
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleContinuous): -100% | 0% | 100%
      layer 1 Rect: 1 rows, colors grey70, alpha 0.2
      layer 2 Vline: 1 rows, colors black
      layer 3 Errorbar: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #CBD993 #D05A7E #D25D7D #D96A79 #E78371 #E9E09A #EDA977 #EDCA8A, alpha 0.5
      layer 4 Point: 12 rows, colors #129790 #27A28C #4CB585 #97C986 #CBD993 #D05A7E #D25D7D #D96A79 #E78371 #E9E09A #EDA977 #EDCA8A, alpha 1

# individual sensitivity plot specifications, every direction

    Code
      cat_spec("sensitivity_both")
    Output
      == sensitivity_both (default palette) ==
      label x: Minimal Important Difference (MID)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 6.750 to 23.250
      y range: -0.750 to 0.750
      x labels: 10 | 15 | 20
      y labels: 105% | 78% | 50% | 78% | 105%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 36 rows, colors #9CCB86 #CF597E #E88471 #E9E29C #EEB479, alpha 1
      layer 2 Hline: 2 rows, colors black
      layer 3 Label: 2 rows, colors black white, text 'Improvement' at x = 15, hjust = 0.5, size = 3.5
      layer 4 Label: 2 rows, colors black white, text 'Deterioration' at x = 15, hjust = 0.5, size = 3.5

---

    Code
      cat_spec("sensitivity_improvement")
    Output
      == sensitivity_improvement (default palette) ==
      label x: Minimal Important Difference (MID)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 6.750 to 23.250
      y range: 0.397 to 1.003
      x labels: 10 | 15 | 20
      y labels: 40% | 50% | 60% | 70% | 80% | 90% | 100%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 18 rows, colors #9CCB86 #CF597E #E88471 #E9E29C #EEB479, alpha 1

---

    Code
      cat_spec("sensitivity_deterioration")
    Output
      == sensitivity_deterioration (default palette) ==
      label x: Minimal Important Difference (MID)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 6.750 to 23.250
      y range: 0.397 to 1.003
      x labels: 10 | 15 | 20
      y labels: 40% | 50% | 60% | 70% | 80% | 90% | 100%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 18 rows, colors #CF597E #E88471 #E9E29C #EEB479, alpha 1

---

    Code
      cat_spec("sensitivity_labelled_mids")
    Output
      == sensitivity_labelled_mids (default palette) ==
      label x: Minimal Important Difference (MID)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetNull
      x range: 0.400 to 3.600
      y range: -0.750 to 0.750
      x labels: [-15.0, 15.0] | [-20.0, 10.0] | [-12.5, 17.5]
      y labels: 105% | 78% | 50% | 78% | 105%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 18 rows, colors #CF597E #DC6F78 #E88471 #EB9C75 #EEB479, alpha 1
      layer 2 Hline: 1 rows, colors black
      layer 3 Label: 1 rows, colors black white, text 'Improvement' at x = 2, hjust = 0.5, size = 3.5
      layer 4 Label: 1 rows, colors black white, text 'Deterioration' at x = 2, hjust = 0.5, size = 3.5

---

    Code
      cat_spec("sensitivity_many_labelled_mids")
    Output
      == sensitivity_many_labelled_mids (default palette) ==
      label x: Minimal Important Difference (MID)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetNull
      x range: 0.400 to 6.600
      y range: -0.750 to 0.750
      x labels: [-5.0, 5.0] | [-10.0, 10.0] | [-15.0, 15.0] | [-20.0, 20.0] | [-25.0, 25.0] | [-30.0, 30.0]
      y labels: 105% | 78% | 50% | 78% | 105%
      x axis label rows: 2
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 36 rows, colors #CF597E #DC6F78 #E88471 #EB9C75 #ECCB8A #EEB479, alpha 1
      layer 2 Hline: 1 rows, colors black
      layer 3 Label: 1 rows, colors black white, text 'Improvement' at x = 3.5, hjust = 0.5, size = 3.5
      layer 4 Label: 1 rows, colors black white, text 'Deterioration' at x = 3.5, hjust = 0.5, size = 3.5

# joint plot specifications, every direction

    Code
      cat_spec("scatter")
    Output
      == scatter (default palette) ==
      label caption: Points: posterior medians. Bars: 95% CrI.
      label x: .epred
      label y: y2
      label colour: Signed Certainty
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -17.283 to 15.283
      x labels: -40 | -20 | 0 | 20
      y labels: -10 | 0 | 10
      scale colour (ScaleContinuous): -100% | 0% | 100%
      layer 1 Rect: 2 rows, colors #a6d96a, alpha 0.2
      layer 2 Rect: 2 rows, colors grey70, alpha 0.2
      layer 3 Vline: 2 rows, colors black
      layer 4 Hline: 2 rows, colors black
      layer 5 Errorbar: 12 rows, colors #129790 #229F8D #35AC87 #6EBD86 #A3CD88 #CAD993 #D35F7C #DC6E78 #E6E19B #E98B72 #ECD08E #EEB179, alpha 0.4
      layer 6 Errorbar: 12 rows, colors #129790 #229F8D #35AC87 #6EBD86 #A3CD88 #CAD993 #D35F7C #DC6E78 #E6E19B #E98B72 #ECD08E #EEB179, alpha 0.4
      layer 7 Point: 12 rows, colors #129790 #229F8D #35AC87 #6EBD86 #A3CD88 #CAD993 #D35F7C #DC6E78 #E6E19B #E98B72 #ECD08E #EEB179, alpha 1

---

    Code
      cat_spec("scatter_tiers")
    Output
      == scatter_tiers (default palette) ==
      label caption: Points: posterior medians. Bars: 95% CrI.
      label x: .epred
      label y: y2
      label colour: Evidence Tier
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -17.283 to 15.283
      x labels: -40 | -20 | 0 | 20
      y labels: -10 | 0 | 10
      scale colour (ScaleDiscrete): Undecided
      layer 1 Rect: 2 rows, colors grey70, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Hline: 2 rows, colors black
      layer 4 Errorbar: 12 rows, colors #009392, alpha 0.4
      layer 5 Errorbar: 12 rows, colors #009392, alpha 0.4
      layer 6 Point: 12 rows, colors #009392, alpha 1

---

    Code
      cat_spec("scatter_no_interval")
    Output
      == scatter_no_interval (default palette) ==
      label caption: Points: posterior medians.
      label x: .epred
      label y: y2
      label colour: Signed Certainty
      facet: FacetNull
      x range: -27.250 to 22.250
      y range: -10.900 to 8.900
      x labels: -20 | -10 | 0 | 10 | 20
      y labels: -10 | -5 | 0 | 5
      scale colour (ScaleContinuous): -100% | 0% | 100%
      layer 1 Rect: 1 rows, colors #a6d96a, alpha 0.2
      layer 2 Rect: 1 rows, colors grey70, alpha 0.2
      layer 3 Vline: 1 rows, colors black
      layer 4 Hline: 1 rows, colors black
      layer 5 Point: 12 rows, colors #129790 #229F8D #35AC87 #6EBD86 #A3CD88 #CAD993 #D35F7C #DC6E78 #E6E19B #E98B72 #ECD08E #EEB179, alpha 1

---

    Code
      cat_spec("joint_sensitivity_both")
    Output
      == joint_sensitivity_both (default palette) ==
      label x: Joint MID (.epred / y2)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 0.400 to 3.600
      y range: -0.750 to 0.750
      x labels: 10.0 / 3.0 | 15.0 / 4.0 | 20.0 / 5.0
      y labels: 105% | 78% | 50% | 78% | 105%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 36 rows, colors #9CCB86 #CF597E #E88471 #E9E29C #EEB479, alpha 1
      layer 2 Hline: 2 rows, colors black
      layer 3 Label: 2 rows, colors black white, text 'Joint Improvement' at x = 2, hjust = 0.5, size = 3.5
      layer 4 Label: 2 rows, colors black white, text 'Joint Deterioration' at x = 2, hjust = 0.5, size = 3.5

---

    Code
      cat_spec("joint_sensitivity_improvement")
    Output
      == joint_sensitivity_improvement (default palette) ==
      label x: Joint MID (.epred / y2)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 0.400 to 3.600
      y range: 0.397 to 1.003
      x labels: 10.0 / 3.0 | 15.0 / 4.0 | 20.0 / 5.0
      y labels: 40% | 50% | 60% | 70% | 80% | 90% | 100%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 18 rows, colors #9CCB86 #CF597E #E88471 #E9E29C #EEB479, alpha 1

---

    Code
      cat_spec("joint_sensitivity_deterioration")
    Output
      == joint_sensitivity_deterioration (default palette) ==
      label x: Joint MID (.epred / y2)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 0.400 to 3.600
      y range: 0.397 to 1.003
      x labels: 10.0 / 3.0 | 15.0 / 4.0 | 20.0 / 5.0
      y labels: 40% | 50% | 60% | 70% | 80% | 90% | 100%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 18 rows, colors #CF597E #E88471 #E9E29C #EEB479, alpha 1

# grayscale plot specifications

    Code
      cat_spec("volcano")
    Output
      == volcano (grayscale palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Signed Certainty
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleContinuous): -100% | 0% | 100%
      layer 1 Rect: 2 rows, colors grey75, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Errorbar: 12 rows, colors #181818 #232323 #373737 #505050 #636363 #6C6C6C #707070 #737373 #7A7A7A #8C8C8C #A3A3A3 #B9B9B9, alpha 0.5
      layer 4 Point: 12 rows, colors #181818 #232323 #373737 #505050 #636363 #6C6C6C #707070 #737373 #7A7A7A #8C8C8C #A3A3A3 #B9B9B9, alpha 1

---

    Code
      cat_spec("volcano_tiers")
    Output
      == volcano_tiers (grayscale palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Evidence Tier
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleDiscrete): Undecided | Practically Equivalent (>97.5% ROPE)
      layer 1 Rect: 2 rows, colors grey75, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Errorbar: 12 rows, colors #666666 #8A8A8A, alpha 0.5
      layer 4 Point: 12 rows, colors #666666 #8A8A8A, alpha 1

---

    Code
      cat_spec("volcano_summary")
    Output
      == volcano_summary (grayscale palette) ==
      label x: « Improvement            Deterioration »
      Posterior Median (with 95% CrI)
      label y: Directed Clinical Certainty
      label colour: Signed Certainty
      label fill: Clinical change
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -0.060 to 1.060
      x labels: -40 | -20 | 0 | 20
      y labels: 0% | 25% | 50% | 75% | 100%
      scale colour (ScaleContinuous): -100% | 0% | 100%
      scale fill (ScaleDiscrete): Improvement | Deterioration
      layer 1 Rect: 2 rows, colors grey75, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Errorbar: 12 rows, colors #181818 #232323 #373737 #505050 #636363 #6C6C6C #707070 #737373 #7A7A7A #8C8C8C #A3A3A3 #B9B9B9, alpha 0.5
      layer 4 Point: 12 rows, colors #181818 #232323 #373737 #505050 #636363 #6C6C6C #707070 #737373 #7A7A7A #8C8C8C #A3A3A3 #B9B9B9, alpha 1
      layer 5 RopeSummary: 4 rows, colors #141414 #949494

---

    Code
      cat_spec("sensitivity_both")
    Output
      == sensitivity_both (grayscale palette) ==
      label x: Minimal Important Difference (MID)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 6.750 to 23.250
      y range: -0.750 to 0.750
      x labels: 10 | 15 | 20
      y labels: 105% | 78% | 50% | 78% | 105%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 36 rows, colors #5C5C5C #808080 #A3A3A3 #C7C7C7 #EBEBEB, alpha 1
      layer 2 Hline: 2 rows, colors black
      layer 3 Label: 2 rows, colors black white, text 'Improvement' at x = 15, hjust = 0.5, size = 3.5
      layer 4 Label: 2 rows, colors black white, text 'Deterioration' at x = 15, hjust = 0.5, size = 3.5

---

    Code
      cat_spec("scatter")
    Output
      == scatter (grayscale palette) ==
      label caption: Points: posterior medians. Bars: 95% CrI.
      label x: .epred
      label y: y2
      label colour: Signed Certainty
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -17.283 to 15.283
      x labels: -40 | -20 | 0 | 20
      y labels: -10 | 0 | 10
      scale colour (ScaleContinuous): -100% | 0% | 100%
      layer 1 Rect: 2 rows, colors grey15, alpha 0.2
      layer 2 Rect: 2 rows, colors grey75, alpha 0.2
      layer 3 Vline: 2 rows, colors black
      layer 4 Hline: 2 rows, colors black
      layer 5 Errorbar: 12 rows, colors #181818 #202020 #2E2E2E #414141 #555555 #646464 #6F6F6F #7C7C7C #919191 #A9A9A9 #BDBDBD #C8C8C8, alpha 0.4
      layer 6 Errorbar: 12 rows, colors #181818 #202020 #2E2E2E #414141 #555555 #646464 #6F6F6F #7C7C7C #919191 #A9A9A9 #BDBDBD #C8C8C8, alpha 0.4
      layer 7 Point: 12 rows, colors #181818 #202020 #2E2E2E #414141 #555555 #646464 #6F6F6F #7C7C7C #919191 #A9A9A9 #BDBDBD #C8C8C8, alpha 1

---

    Code
      cat_spec("scatter_tiers")
    Output
      == scatter_tiers (grayscale palette) ==
      label caption: Points: posterior medians. Bars: 95% CrI.
      label x: .epred
      label y: y2
      label colour: Evidence Tier
      facet: FacetWrap by group
      x range: -40.016 to 35.016
      y range: -17.283 to 15.283
      x labels: -40 | -20 | 0 | 20
      y labels: -10 | 0 | 10
      scale colour (ScaleDiscrete): Undecided
      layer 1 Rect: 2 rows, colors grey75, alpha 0.2
      layer 2 Vline: 2 rows, colors black
      layer 3 Hline: 2 rows, colors black
      layer 4 Errorbar: 12 rows, colors #8A8A8A, alpha 0.4
      layer 5 Errorbar: 12 rows, colors #8A8A8A, alpha 0.4
      layer 6 Point: 12 rows, colors #8A8A8A, alpha 1

---

    Code
      cat_spec("joint_sensitivity_improvement")
    Output
      == joint_sensitivity_improvement (grayscale palette) ==
      label x: Joint MID (.epred / y2)
      label y: Certainty Threshold
      label fill: Proportion Certain
      facet: FacetWrap by group
      x range: 0.400 to 3.600
      y range: 0.397 to 1.003
      x labels: 10.0 / 3.0 | 15.0 / 4.0 | 20.0 / 5.0
      y labels: 40% | 50% | 60% | 70% | 80% | 90% | 100%
      scale fill (ScaleContinuous): 0% | 25% | 50% | 75% | 100%
      layer 1 Tile: 18 rows, colors #5C5C5C #808080 #A3A3A3 #C7C7C7 #EBEBEB, alpha 1

# an invalid palette option is an error that names the plot call

    Code
      plot(ind)
    Condition
      Error in `plot()`:
      x Option `peoplenotp.palette` must be "default" or "grayscale".
      i Received "rainbow".

