# individual print: 1, 3, and 10 MIDs

    Code
      print(cs$individual_1mid$x)
    Output
      # Evidence Matrix
      
      Evidence tier                        | MID = 15.0
      -------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%)
      Undecided                            | 11 (91.7%)
      Practically Equivalent (>97.5% ROPE) |   1 (8.3%)
      Probable Improvement (>97.5%)        |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%)
      
      Note: lower is better; 12 individuals; cells are n (%).

---

    Code
      print(cs$individual_3mid$x)
    Output
      # Evidence Matrix
      
      Evidence tier                        | MID = 10.0 | MID = 15.0 | MID = 20.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Undecided                            | 11 (91.7%) | 11 (91.7%) |  8 (66.7%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%) |   1 (8.3%) |  4 (33.3%)
      Probable Improvement (>97.5%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Definite Improvement (>99%)          |   1 (8.3%) |   0 (0.0%) |   0 (0.0%)
      
      Note: lower is better; 12 individuals; cells are n (%).

---

    Code
      print(cs$individual_10mid$x)
    Output
      # Evidence Matrix
      
      Evidence tier                        | MID = 10.0 | MID = 14.0 | MID = 19.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Undecided                            | 11 (91.7%) | 11 (91.7%) |  9 (75.0%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%) |   1 (8.3%) |  3 (25.0%)
      Probable Improvement (>97.5%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Definite Improvement (>99%)          |   1 (8.3%) |   0 (0.0%) |   0 (0.0%)
      
      Note: lower is better; 12 individuals; cells are n (%); 3 of 10 MIDs shown.

---

    Code
      print(cs$individual_10mid_all$x, mid_select = 10:19)
    Output
      # Evidence Matrix
      
      Evidence tier                        | MID = 10.0 | MID = 11.0 | MID = 12.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Undecided                            | 11 (91.7%) | 11 (91.7%) | 11 (91.7%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Improvement (>97.5%)        |   0 (0.0%) |   1 (8.3%) |   1 (8.3%)
      Definite Improvement (>99%)          |   1 (8.3%) |   0 (0.0%) |   0 (0.0%)
      
      Evidence tier                        | MID = 13.0 | MID = 14.0 | MID = 15.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Undecided                            | 11 (91.7%) | 11 (91.7%) | 11 (91.7%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%) |   1 (8.3%) |   1 (8.3%)
      Probable Improvement (>97.5%)        |   1 (8.3%) |   0 (0.0%) |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      
      Evidence tier                        | MID = 16.0 | MID = 17.0 | MID = 18.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Undecided                            | 10 (83.3%) |  9 (75.0%) |  9 (75.0%)
      Practically Equivalent (>97.5% ROPE) |  2 (16.7%) |  3 (25.0%) |  3 (25.0%)
      Probable Improvement (>97.5%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      
      Evidence tier                        | MID = 19.0
      -------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%)
      Undecided                            |  9 (75.0%)
      Practically Equivalent (>97.5% ROPE) |  3 (25.0%)
      Probable Improvement (>97.5%)        |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%)
      
      Note: lower is better; 12 individuals; cells are n (%).

# individual print: .by groups, formats, long titles

    Code
      print(cs$individual_by$x)
    Output
      # Evidence Matrix (group = Waitlist, n = 6)
      
      Evidence tier                        | MID = 10.0 | MID = 15.0 | MID = 20.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Undecided                            |  5 (83.3%) | 6 (100.0%) |  5 (83.3%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%) |   0 (0.0%) |  1 (16.7%)
      Probable Improvement (>97.5%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Definite Improvement (>99%)          |  1 (16.7%) |   0 (0.0%) |   0 (0.0%)
      
      # Evidence Matrix (group = Intervention, n = 6)
      
      Evidence tier                        | MID = 10.0 | MID = 15.0 | MID = 20.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Undecided                            | 6 (100.0%) |  5 (83.3%) |  3 (50.0%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%) |  1 (16.7%) |  3 (50.0%)
      Probable Improvement (>97.5%)        |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%) |   0 (0.0%) |   0 (0.0%)
      
      Note: lower is better; 12 individuals in 2 groups; cells are n (%).

---

    Code
      print(cs$individual_count$x, format = "count")
    Output
      # Evidence Matrix (group = Waitlist, n = 6)
      
      Evidence tier                        | MID = 10.0 | MID = 15.0 | MID = 20.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |          0 |          0 |          0
      Probable Deterioration (>97.5%)      |          0 |          0 |          0
      Undecided                            |          5 |          6 |          5
      Practically Equivalent (>97.5% ROPE) |          0 |          0 |          1
      Probable Improvement (>97.5%)        |          0 |          0 |          0
      Definite Improvement (>99%)          |          1 |          0 |          0
      
      # Evidence Matrix (group = Intervention, n = 6)
      
      Evidence tier                        | MID = 10.0 | MID = 15.0 | MID = 20.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |          0 |          0 |          0
      Probable Deterioration (>97.5%)      |          0 |          0 |          0
      Undecided                            |          6 |          5 |          3
      Practically Equivalent (>97.5% ROPE) |          0 |          1 |          3
      Probable Improvement (>97.5%)        |          0 |          0 |          0
      Definite Improvement (>99%)          |          0 |          0 |          0
      
      Note: lower is better; 12 individuals in 2 groups; cells are n.

---

    Code
      print(cs$individual_prop$x, format = "prop", digits = c(percent = 0))
    Output
      # Evidence Matrix (group = Waitlist, n = 6)
      
      Evidence tier                        | MID = 10.0 | MID = 15.0 | MID = 20.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |         0% |         0% |         0%
      Probable Deterioration (>97.5%)      |         0% |         0% |         0%
      Undecided                            |        83% |       100% |        83%
      Practically Equivalent (>97.5% ROPE) |         0% |         0% |        17%
      Probable Improvement (>97.5%)        |         0% |         0% |         0%
      Definite Improvement (>99%)          |        17% |         0% |         0%
      
      # Evidence Matrix (group = Intervention, n = 6)
      
      Evidence tier                        | MID = 10.0 | MID = 15.0 | MID = 20.0
      ---------------------------------------------------------------------------
      Definite Deterioration (>99%)        |         0% |         0% |         0%
      Probable Deterioration (>97.5%)      |         0% |         0% |         0%
      Undecided                            |       100% |        83% |        50%
      Practically Equivalent (>97.5% ROPE) |         0% |        17% |        50%
      Probable Improvement (>97.5%)        |         0% |         0% |         0%
      Definite Improvement (>99%)          |         0% |         0% |         0%
      
      Note: lower is better; 12 individuals in 2 groups; cells are %.

---

    Code
      print(cs$individual_long_titles$x)
    Output
      # Evidence Matrix (group = A rather long name for the waiting list control
          condition, site = Heidelberg University Hospital, n = 6)
      
      Evidence tier                        | MID = 15.0
      -------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%)
      Undecided                            | 6 (100.0%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%)
      Probable Improvement (>97.5%)        |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%)
      
      # Evidence Matrix (group = A rather long name for the waiting list control
          condition, site = Site B, n = 6)
      
      Evidence tier                        | MID = 15.0
      -------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%)
      Undecided                            | 6 (100.0%)
      Practically Equivalent (>97.5% ROPE) |   0 (0.0%)
      Probable Improvement (>97.5%)        |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%)
      
      # Evidence Matrix (group = A rather long name for the intervention condition,
          site = Heidelberg University Hospital, n = 6)
      
      Evidence tier                        | MID = 15.0
      -------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%)
      Undecided                            |  5 (83.3%)
      Practically Equivalent (>97.5% ROPE) |  1 (16.7%)
      Probable Improvement (>97.5%)        |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%)
      
      # Evidence Matrix (group = A rather long name for the intervention condition,
          site = Site B, n = 6)
      
      Evidence tier                        | MID = 15.0
      -------------------------------------------------
      Definite Deterioration (>99%)        |   0 (0.0%)
      Probable Deterioration (>97.5%)      |   0 (0.0%)
      Undecided                            |  5 (83.3%)
      Practically Equivalent (>97.5% ROPE) |  1 (16.7%)
      Probable Improvement (>97.5%)        |   0 (0.0%)
      Definite Improvement (>99%)          |   0 (0.0%)
      
      Note: lower is better; 24 individuals in 4 groups; cells are n (%).

# individual print: asymmetric, mixed, and integer MIDs

    Code
      print(cs$individual_asymmetric$x)
    Output
      # Evidence Matrix
      
      Evidence tier                        | MID = [-15.0, 15.0] | MID = [-20.0, 10.0]
      --------------------------------------------------------------------------------
      Definite Deterioration (>99%)        |            0 (0.0%) |            0 (0.0%)
      Probable Deterioration (>97.5%)      |            0 (0.0%) |            0 (0.0%)
      Undecided                            |          11 (91.7%) |          11 (91.7%)
      Practically Equivalent (>97.5% ROPE) |            1 (8.3%) |            1 (8.3%)
      Probable Improvement (>97.5%)        |            0 (0.0%) |            0 (0.0%)
      Definite Improvement (>99%)          |            0 (0.0%) |            0 (0.0%)
      
      Evidence tier                        |          MID = 12.5
      ----------------------------------------------------------
      Definite Deterioration (>99%)        |            0 (0.0%)
      Probable Deterioration (>97.5%)      |            0 (0.0%)
      Undecided                            |          11 (91.7%)
      Practically Equivalent (>97.5% ROPE) |            0 (0.0%)
      Probable Improvement (>97.5%)        |            1 (8.3%)
      Definite Improvement (>99%)          |            0 (0.0%)
      
      Note: lower is better; 12 individuals; cells are n (%).

---

    Code
      print(cs$individual_integer_list$x)
    Output
      # Evidence Matrix
      
      Evidence tier                        | MID = [-15.0, 15.0] |          MID = 20.0
      --------------------------------------------------------------------------------
      Definite Deterioration (>99%)        |            0 (0.0%) |            0 (0.0%)
      Probable Deterioration (>97.5%)      |            0 (0.0%) |            0 (0.0%)
      Undecided                            |          11 (91.7%) |           8 (66.7%)
      Practically Equivalent (>97.5% ROPE) |            1 (8.3%) |           4 (33.3%)
      Probable Improvement (>97.5%)        |            0 (0.0%) |            0 (0.0%)
      Definite Improvement (>99%)          |            0 (0.0%) |            0 (0.0%)
      
      Note: higher is better; 12 individuals; cells are n (%).

# single-case print

    Code
      print(cs$single_symmetric$x)
    Output
      # Individual Certainty
      Median change = -16.82, 95% CrI [-28.42, -5.21], PD = 99.7%
      
      Probability   | MID = 10.0 | MID = 15.0 | MID = 20.0
      ----------------------------------------------------
      Improvement   |      87.3% |      62.0% |      29.7%
      ROPE          |      12.7% |      38.0% |      70.3%
      Deterioration |       0.0% |       0.0% |       0.0%
      Evidence tier |  Undecided |  Undecided |  Undecided
      
      Note: lower is better; 1 individual; cells are posterior probabilities.

---

    Code
      print(cs$single_asymmetric$x)
    Output
      # Individual Certainty (id = P03, group = Waitlist)
      Median change = -16.82, 95% CrI [-28.42, -5.21], PD = 99.7%
      
      Probability   | MID = [-15.0, 15.0] | MID = [-20.0, 10.0] | MID = [-12.5, 17.5]
      -------------------------------------------------------------------------------
      Improvement   |               62.0% |               29.7% |               76.3%
      ROPE          |               38.0% |               70.3% |               23.7%
      Deterioration |                0.0% |                0.0% |                0.0%
      Evidence tier |           Undecided |           Undecided |           Undecided
      
      Note: lower is better; 1 individual; cells are posterior probabilities.

---

    Code
      print(cs$single_digits_ci$x, digits = c(estimate = 3, percent = 0))
    Output
      # Individual Certainty
      Median change = -16.818, 90% CrI [-26.601, -7.035], PD = 100%
      
      Probability   | MID = 15.0
      --------------------------
      Improvement   |         0%
      ROPE          |        38%
      Deterioration |        62%
      Evidence tier |  Undecided
      
      Note: higher is better; 1 individual; cells are posterior probabilities.

# joint print

    Code
      print(cs$joint_3steps$x)
    Output
      # Joint Evidence Matrix
      
      Evidence tier                        | MID = 10.0 / 3.0 | MID = 15.0 / 4.0
      --------------------------------------------------------------------------
      Definite Deterioration (>99%)        |         0 (0.0%) |         0 (0.0%)
      Probable Deterioration (>97.5%)      |         0 (0.0%) |         0 (0.0%)
      Undecided                            |      12 (100.0%) |      12 (100.0%)
      Practically Equivalent (>97.5% ROPE) |         0 (0.0%) |         0 (0.0%)
      Probable Improvement (>97.5%)        |         0 (0.0%) |         0 (0.0%)
      Definite Improvement (>99%)          |         0 (0.0%) |         0 (0.0%)
      
      Evidence tier                        | MID = 20.0 / 5.0
      -------------------------------------------------------
      Definite Deterioration (>99%)        |         0 (0.0%)
      Probable Deterioration (>97.5%)      |         0 (0.0%)
      Undecided                            |      12 (100.0%)
      Practically Equivalent (>97.5% ROPE) |         0 (0.0%)
      Probable Improvement (>97.5%)        |         0 (0.0%)
      Definite Improvement (>99%)          |         0 (0.0%)
      
      Note: .epred: lower is better; y2: higher is better; 12 individuals;
            cells are n (%).

---

    Code
      print(cs$joint_by$x)
    Output
      # Joint Evidence Matrix (group = Waitlist, n = 6)
      
      Evidence tier                        | MID = [-15.0, 15.0] / [-3.0, 4.0]
      ------------------------------------------------------------------------
      Definite Deterioration (>99%)        |                          0 (0.0%)
      Probable Deterioration (>97.5%)      |                          0 (0.0%)
      Undecided                            |                        6 (100.0%)
      Practically Equivalent (>97.5% ROPE) |                          0 (0.0%)
      Probable Improvement (>97.5%)        |                          0 (0.0%)
      Definite Improvement (>99%)          |                          0 (0.0%)
      
      # Joint Evidence Matrix (group = Intervention, n = 6)
      
      Evidence tier                        | MID = [-15.0, 15.0] / [-3.0, 4.0]
      ------------------------------------------------------------------------
      Definite Deterioration (>99%)        |                          0 (0.0%)
      Probable Deterioration (>97.5%)      |                          0 (0.0%)
      Undecided                            |                        6 (100.0%)
      Practically Equivalent (>97.5% ROPE) |                          0 (0.0%)
      Probable Improvement (>97.5%)        |                          0 (0.0%)
      Definite Improvement (>99%)          |                          0 (0.0%)
      
      Note: .epred: lower is better; y2: higher is better; 12 individuals in 2 groups;
            cells are n (%).

---

    Code
      print(cs$joint_single$x)
    Output
      # Joint Individual Certainty
      .epred: median change = -16.82, 95% CrI [-28.42, -5.21], PD = 99.7%
      y2: median change = 4.73, 95% CrI [-1.08, 10.53], PD = 94.3%
      Joint PD = 94.3%
      
      Probability         | MID = 10.0 / 3.0 | MID = 15.0 / 4.0 | MID = 20.0 / 5.0
      ----------------------------------------------------------------------------
      Joint improvement   |            71.7% |            59.7% |            29.7%
      Joint ROPE          |            12.0% |            37.7% |            53.7%
      Joint deterioration |             0.0% |             0.0% |             0.0%
      Evidence tier       |        Undecided |        Undecided |        Undecided
      
      Note: .epred: lower is better; y2: higher is better; 1 individual;
            cells are posterior probabilities.

---

    Code
      print(cs$joint_three_outcomes$x)
    Output
      # Joint Evidence Matrix
      
      MID = [-15.0, 15.0] / [-3.0, 4.0] / [-2.5, 2.5]
      
      Evidence tier                        |       Value
      --------------------------------------------------
      Definite Deterioration (>99%)        |    0 (0.0%)
      Probable Deterioration (>97.5%)      |    0 (0.0%)
      Undecided                            | 12 (100.0%)
      Practically Equivalent (>97.5% ROPE) |    0 (0.0%)
      Probable Improvement (>97.5%)        |    0 (0.0%)
      Definite Improvement (>99%)          |    0 (0.0%)
      
      MID = [-20.0, 10.0] / [-3.0, 4.0] / [-2.5, 2.5]
      
      Evidence tier                        |       Value
      --------------------------------------------------
      Definite Deterioration (>99%)        |    0 (0.0%)
      Probable Deterioration (>97.5%)      |    0 (0.0%)
      Undecided                            | 12 (100.0%)
      Practically Equivalent (>97.5% ROPE) |    0 (0.0%)
      Probable Improvement (>97.5%)        |    0 (0.0%)
      Definite Improvement (>99%)          |    0 (0.0%)
      
      Note: .epred: lower is better; y2: higher is better; y3: lower is better;
            12 individuals; cells are n (%).

# cohort print

    Code
      print(cs$cohort_1mid$x)
    Output
      # Cohort Certainty
      
      Proportion    |        MID = 15.0
      ---------------------------------
      Improvement   |  25.0 [0.0, 50.0]
      ROPE          | 58.3 [50.0, 66.7]
      Deterioration |  16.7 [0.0, 41.7]
      
      Note: lower is better; 12 individuals; 300 draws;
            cells are median [95% CrI], in %.

---

    Code
      print(cs$cohort_10mid$x)
    Output
      # Cohort Certainty
      
      Proportion    |        MID = 10.0 |        MID = 14.0 |        MID = 19.0
      -------------------------------------------------------------------------
      Improvement   |  33.3 [8.3, 58.3] |  25.0 [0.0, 50.0] |  16.7 [0.0, 41.7]
      ROPE          | 41.7 [33.3, 41.7] | 58.3 [50.0, 58.3] | 75.0 [58.3, 83.3]
      Deterioration |  25.0 [0.0, 50.0] |  16.7 [0.0, 41.7] |   8.3 [0.0, 33.3]
      
      Note: lower is better; 12 individuals; 300 draws;
            cells are median [95% CrI], in %; 3 of 10 MIDs shown.

---

    Code
      print(cs$cohort_10mid_all$x, mid_select = 10:19)
    Output
      # Cohort Certainty
      
      Proportion    |        MID = 10.0 |        MID = 11.0 |        MID = 12.0
      -------------------------------------------------------------------------
      Improvement   |  33.3 [8.3, 58.3] |  33.3 [8.3, 58.3] |  33.3 [8.3, 54.4]
      ROPE          | 41.7 [33.3, 41.7] | 41.7 [41.7, 50.0] | 50.0 [41.7, 50.0]
      Deterioration |  25.0 [0.0, 50.0] |  25.0 [0.0, 46.0] |  16.7 [0.0, 41.7]
      
      Proportion    |        MID = 13.0 |        MID = 14.0 |        MID = 15.0
      -------------------------------------------------------------------------
      Improvement   |  25.0 [8.3, 50.0] |  25.0 [0.0, 50.0] |  25.0 [0.0, 50.0]
      ROPE          | 50.0 [50.0, 58.3] | 58.3 [50.0, 58.3] | 58.3 [50.0, 66.7]
      Deterioration |  16.7 [0.0, 41.7] |  16.7 [0.0, 41.7] |  16.7 [0.0, 41.7]
      
      Proportion    |        MID = 16.0 |        MID = 17.0 |        MID = 18.0
      -------------------------------------------------------------------------
      Improvement   |  25.0 [0.0, 46.0] |  16.7 [0.0, 41.7] |  16.7 [0.0, 41.7]
      ROPE          | 66.7 [50.0, 66.7] | 66.7 [58.3, 75.0] | 75.0 [58.3, 75.0]
      Deterioration |   8.3 [0.0, 33.3] |   8.3 [0.0, 33.3] |   8.3 [0.0, 33.3]
      
      Proportion    |        MID = 19.0
      ---------------------------------
      Improvement   |  16.7 [0.0, 41.7]
      ROPE          | 75.0 [58.3, 83.3]
      Deterioration |   8.3 [0.0, 33.3]
      
      Note: lower is better; 12 individuals; 300 draws;
            cells are median [95% CrI], in %.

---

    Code
      print(cs$cohort_by$x)
    Output
      # Cohort Certainty (group = Waitlist, n = 6)
      
      Proportion    |         MID = 10.0 |         MID = 15.0 |         MID = 20.0
      ----------------------------------------------------------------------------
      Improvement   | 66.7 [16.7, 100.0] |  50.0 [0.0, 100.0] |   33.3 [0.0, 83.3]
      ROPE          |   33.3 [0.0, 83.3] |  50.0 [0.0, 100.0] | 66.7 [16.7, 100.0]
      Deterioration |     0.0 [0.0, 0.0] |     0.0 [0.0, 0.0] |     0.0 [0.0, 0.0]
      
      # Cohort Certainty (group = Intervention, n = 6)
      
      Proportion    |         MID = 10.0 |         MID = 15.0 |         MID = 20.0
      ----------------------------------------------------------------------------
      Improvement   |    0.0 [0.0, 16.7] |     0.0 [0.0, 0.0] |     0.0 [0.0, 0.0]
      ROPE          |   50.0 [0.0, 83.3] | 66.7 [16.7, 100.0] | 91.7 [50.0, 100.0]
      Deterioration |  50.0 [0.0, 100.0] |   33.3 [0.0, 83.3] |    8.3 [0.0, 50.0]
      
      Note: lower is better; 12 individuals in 2 groups; 300 draws;
            cells are median [95% CrI], in %.

---

    Code
      print(cs$cohort_asymmetric$x, digits = c(percent = 2))
    Output
      # Cohort Certainty
      
      Proportion    |  MID = [-15.0, 10.0]
      ------------------------------------
      Improvement   |  25.00 [0.00, 50.00]
      ROPE          | 50.00 [50.00, 58.33]
      Deterioration |  25.00 [0.00, 50.00]
      
      Note: higher is better; 12 individuals; 300 draws;
            cells are median [95% CrI], in %.

# invalid digits are rejected with the print call

    Code
      print(x, digits = 1)
    Condition
      Error in `print()`:
      x Argument `digits` must be a named vector of non-negative whole numbers with names "estimate" and/or "percent".
      i Example: `digits = c(estimate = 3, percent = 0)`. Received 1.

