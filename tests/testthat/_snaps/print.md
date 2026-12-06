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
            cells are posterior probabilities;
            joint shares do not sum to 100% (mixed results).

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

# per-group print: snapshots

    Code
      print(cs$per_group_3$x)
    Output
      # Individual Certainty (week, n = 1 per group)
      
      MID = 2.0
      
      week |      Median [95% CrI] |    PD | Improvement |  ROPE | Deterioration
      --------------------------------------------------------------------------
      W1   | -7.00 [-12.76, -1.24] | 99.0% |       95.0% |  5.0% |          0.0%
      W2   |   -1.50 [-7.26, 4.26] | 69.0% |       43.5% | 44.5% |         12.0%
      W3   |    4.00 [-1.76, 9.76] | 91.0% |        2.5% | 22.5% |         75.0%
      
      MID = 4.0
      
      week |      Median [95% CrI] |    PD | Improvement |  ROPE | Deterioration
      --------------------------------------------------------------------------
      W1   | -7.00 [-12.76, -1.24] | 99.0% |       84.0% | 16.0% |          0.0%
      W2   |   -1.50 [-7.26, 4.26] | 69.0% |       20.0% | 76.5% |          3.5%
      W3   |    4.00 [-1.76, 9.76] | 91.0% |        0.5% | 49.5% |         50.0%
      
      MID = 6.0
      
      week |      Median [95% CrI] |    PD | Improvement |  ROPE | Deterioration
      --------------------------------------------------------------------------
      W1   | -7.00 [-12.76, -1.24] | 99.0% |       63.0% | 37.0% |          0.0%
      W2   |   -1.50 [-7.26, 4.26] | 69.0% |        6.5% | 93.0% |          0.5%
      W3   |    4.00 [-1.76, 9.76] | 91.0% |        0.0% | 75.0% |         25.0%
      
      Note: lower is better; 3 groups, 1 individual each;
            Median is the posterior median change; cells are posterior probabilities.

---

    Code
      print(cs$per_group_11_mid$x, mid_select = 4)
    Output
      # Individual Certainty (week, n = 1 per group)
      
      MID = 4.0
      
      week |      Median [95% CrI] |    PD | Improvement |  ROPE | Deterioration
      --------------------------------------------------------------------------
      W1   | -7.00 [-12.76, -1.24] | 99.0% |       84.0% | 16.0% |          0.0%
      W2   | -5.90 [-11.66, -0.14] | 97.5% |       73.5% | 26.5% |          0.0%
      W3   |  -4.80 [-10.56, 0.96] | 94.5% |       60.5% | 39.5% |          0.0%
      W4   |   -3.70 [-9.46, 2.06] | 89.0% |       46.0% | 53.5% |          0.5%
      W5   |   -2.60 [-8.36, 3.16] | 80.5% |       32.0% | 66.5% |          1.5%
      W6   |   -1.50 [-7.26, 4.26] | 69.0% |       20.0% | 76.5% |          3.5%
      W7   |   -0.40 [-6.16, 5.36] | 55.5% |       11.5% | 81.5% |          7.0%
      W8   |    0.70 [-5.06, 6.46] | 59.0% |        6.0% | 80.5% |         13.5%
      W9   |    1.80 [-3.96, 7.56] | 72.5% |        2.5% | 74.5% |         23.0%
      W10  |    2.90 [-2.86, 8.66] | 83.5% |        1.0% | 63.5% |         35.5%
      W11  |    4.00 [-1.76, 9.76] | 91.0% |        0.5% | 49.5% |         50.0%
      
      Note: lower is better; 11 groups, 1 individual each;
            Median is the posterior median change; cells are posterior probabilities;
            1 of 3 MIDs shown.

---

    Code
      print(cs$per_group_30_mid$x, mid_select = 4)
    Output
      # Individual Certainty (week, n = 1 per group)
      
      MID = 4.0
      
      week |      Median [95% CrI] |    PD | Improvement |  ROPE | Deterioration
      --------------------------------------------------------------------------
      W1   | -7.00 [-12.76, -1.24] | 99.0% |       84.0% | 16.0% |          0.0%
      W2   | -6.62 [-12.38, -0.86] | 98.5% |       81.0% | 19.0% |          0.0%
      W3   | -6.24 [-12.00, -0.48] | 98.0% |       77.5% | 22.5% |          0.0%
      W4   | -5.86 [-11.63, -0.10] | 97.5% |       73.5% | 26.5% |          0.0%
      W5   |  -5.48 [-11.25, 0.28] | 96.5% |       69.0% | 31.0% |          0.0%
      W6   |  -5.10 [-10.87, 0.66] | 95.5% |       64.5% | 35.5% |          0.0%
      W7   |  -4.72 [-10.49, 1.04] | 94.0% |       59.5% | 40.5% |          0.0%
      W8   |  -4.34 [-10.11, 1.42] | 92.5% |       54.5% | 45.0% |          0.5%
      W9   |   -3.97 [-9.73, 1.80] | 90.5% |       49.5% | 50.0% |          0.5%
      W10  |   -3.59 [-9.35, 2.18] | 88.5% |       44.5% | 55.0% |          0.5%
      W11  |   -3.21 [-8.97, 2.56] | 85.5% |       39.5% | 59.5% |          1.0%
      W12  |   -2.83 [-8.59, 2.94] | 82.5% |       35.0% | 64.0% |          1.0%
      W13  |   -2.45 [-8.21, 3.31] | 79.5% |       30.0% | 68.5% |          1.5%
      W14  |   -2.07 [-7.83, 3.69] | 75.5% |       26.0% | 72.0% |          2.0%
      W15  |   -1.69 [-7.45, 4.07] | 71.5% |       22.0% | 75.0% |          3.0%
      W16  |   -1.31 [-7.07, 4.45] | 67.0% |       18.5% | 77.5% |          4.0%
      W17  |   -0.93 [-6.69, 4.83] | 62.0% |       15.5% | 79.5% |          5.0%
      W18  |   -0.55 [-6.31, 5.21] | 57.5% |       12.5% | 81.0% |          6.5%
      W19  |   -0.17 [-5.94, 5.59] | 52.5% |       10.0% | 82.0% |          8.0%
      W20  |    0.21 [-5.56, 5.97] | 52.5% |        8.0% | 81.5% |         10.5%
      W21  |    0.59 [-5.18, 6.35] | 57.5% |        6.5% | 80.5% |         13.0%
      W22  |    0.97 [-4.80, 6.73] | 62.5% |        5.0% | 79.5% |         15.5%
      W23  |    1.34 [-4.42, 7.11] | 67.5% |        3.5% | 77.5% |         19.0%
      W24  |    1.72 [-4.04, 7.49] | 71.5% |        3.0% | 74.5% |         22.5%
      W25  |    2.10 [-3.66, 7.87] | 76.0% |        2.0% | 71.5% |         26.5%
      W26  |    2.48 [-3.28, 8.25] | 79.5% |        1.5% | 68.0% |         30.5%
      W27  |    2.86 [-2.90, 8.63] | 83.0% |        1.0% | 64.0% |         35.0%
      W28  |    3.24 [-2.52, 9.00] | 86.0% |        1.0% | 59.0% |         40.0%
      W29  |    3.62 [-2.14, 9.38] | 88.5% |        0.5% | 54.5% |         45.0%
      W30  |    4.00 [-1.76, 9.76] | 91.0% |        0.5% | 49.5% |         50.0%
      
      Note: lower is better; 30 groups, 1 individual each;
            Median is the posterior median change; cells are posterior probabilities;
            1 of 3 MIDs shown.

---

    Code
      print(cs$per_group_long_labels$x)
    Output
      # Individual Certainty (week, n = 1 per group)
      
      MID = 4.0
      
      week       |      Median [95% CrI] |    PD | Improvement |  ROPE | Deterioration
      --------------------------------------------------------------------------------
      A very ... | -7.00 [-12.76, -1.24] | 99.0% |       84.0% | 16.0% |          0.0%
      B          |   -1.50 [-7.26, 4.26] | 69.0% |       20.0% | 76.5% |          3.5%
      Zurich ... |    4.00 [-1.76, 9.76] | 91.0% |        0.5% | 49.5% |         50.0%
      
      Note: lower is better; 3 groups, 1 individual each;
            Median is the posterior median change; cells are posterior probabilities.

---

    Code
      print(cs$per_group_multi_by$x)
    Output
      # Individual Certainty (week / site, n = 1 per group)
      
      MID = 4.0
      
      week / site |      Median [95% CrI] |    PD | Improv. |  ROPE | Deterior.
      -------------------------------------------------------------------------
      W1 / North  | -7.00 [-12.76, -1.24] | 99.0% |   84.0% | 16.0% |      0.0%
      W2 / South  |   -3.33 [-9.10, 2.43] | 86.5% |   41.0% | 58.5% |      0.5%
      W3 / North  |    0.33 [-5.43, 6.10] | 54.5% |    7.5% | 81.5% |     11.0%
      W4 / South  |    4.00 [-1.76, 9.76] | 91.0% |    0.5% | 49.5% |     50.0%
      
      Note: lower is better; 4 groups, 1 individual each;
            Median is the posterior median change; cells are posterior probabilities.

---

    Code
      print(cs$per_group_joint_3$x)
    Output
      # Joint Individual Certainty (week, n = 1 per group)
      
      week | Outcome |      Median [95% CrI] |    PD
      ----------------------------------------------
      W1   |  .epred | -7.00 [-12.76, -1.24] | 99.0%
      W1   |      y2 |     4.00 [0.16, 7.84] | 97.5%
      W2   |  .epred |   -1.50 [-7.26, 4.26] | 69.0%
      W2   |      y2 |    0.50 [-3.34, 4.34] | 60.0%
      W3   |  .epred |    4.00 [-1.76, 9.76] | 91.0%
      W3   |      y2 |   -3.00 [-6.84, 0.84] | 93.5%
      
      MID = 2.0 / 1.0
      
      week | Joint PD | Joint improvement | Joint ROPE | Joint deterioration
      ----------------------------------------------------------------------
      W1   |    97.5% |             93.5% |       4.5% |                0.0%
      W2   |    60.0% |             40.0% |      34.0% |               12.0%
      W3   |    91.0% |              2.5% |      13.5% |               75.0%
      
      MID = 4.0 / 2.0
      
      week | Joint PD | Joint improvement | Joint ROPE | Joint deterioration
      ----------------------------------------------------------------------
      W1   |    97.5% |             84.0% |      16.0% |                0.0%
      W2   |    60.0% |             20.0% |      67.0% |                3.5%
      W3   |    91.0% |              0.5% |      30.5% |               50.0%
      
      MID = 6.0 / 3.0
      
      week | Joint PD | Joint improvement | Joint ROPE | Joint deterioration
      ----------------------------------------------------------------------
      W1   |    97.5% |             63.0% |      31.0% |                0.0%
      W2   |    60.0% |              6.5% |      85.5% |                0.5%
      W3   |    91.0% |              0.0% |      50.0% |               25.0%
      
      Note: .epred: lower is better; y2: higher is better;
            3 groups, 1 individual each;
            Median is the posterior median change of each outcome;
            cells are posterior probabilities;
            joint shares do not sum to 100% (mixed results).

---

    Code
      print(cs$per_group_joint_11_mid$x, mid_select = "4.0 / 2.0")
    Output
      # Joint Individual Certainty (week, n = 1 per group)
      
      week | Outcome |      Median [95% CrI] |    PD
      ----------------------------------------------
      W1   |  .epred | -7.00 [-12.76, -1.24] | 99.0%
      W1   |      y2 |     4.00 [0.16, 7.84] | 97.5%
      W2   |  .epred | -5.90 [-11.66, -0.14] | 97.5%
      W2   |      y2 |    3.30 [-0.54, 7.14] | 95.0%
      W3   |  .epred |  -4.80 [-10.56, 0.96] | 94.5%
      W3   |      y2 |    2.60 [-1.24, 6.44] | 90.5%
      W4   |  .epred |   -3.70 [-9.46, 2.06] | 89.0%
      W4   |      y2 |    1.90 [-1.94, 5.74] | 83.0%
      W5   |  .epred |   -2.60 [-8.36, 3.16] | 80.5%
      W5   |      y2 |    1.20 [-2.64, 5.04] | 72.5%
      W6   |  .epred |   -1.50 [-7.26, 4.26] | 69.0%
      W6   |      y2 |    0.50 [-3.34, 4.34] | 60.0%
      W7   |  .epred |   -0.40 [-6.16, 5.36] | 55.5%
      W7   |      y2 |   -0.20 [-4.04, 3.64] | 54.0%
      W8   |  .epred |    0.70 [-5.06, 6.46] | 59.0%
      W8   |      y2 |   -0.90 [-4.74, 2.94] | 67.5%
      W9   |  .epred |    1.80 [-3.96, 7.56] | 72.5%
      W9   |      y2 |   -1.60 [-5.44, 2.24] | 79.0%
      W10  |  .epred |    2.90 [-2.86, 8.66] | 83.5%
      W10  |      y2 |   -2.30 [-6.14, 1.54] | 87.5%
      W11  |  .epred |    4.00 [-1.76, 9.76] | 91.0%
      W11  |      y2 |   -3.00 [-6.84, 0.84] | 93.5%
      
      MID = 4.0 / 2.0
      
      week | Joint PD | Joint improvement | Joint ROPE | Joint deterioration
      ----------------------------------------------------------------------
      W1   |    97.5% |             84.0% |      16.0% |                0.0%
      W2   |    95.0% |             73.5% |      25.5% |                0.0%
      W3   |    90.5% |             60.5% |      37.0% |                0.0%
      W4   |    83.0% |             46.0% |      49.5% |                0.5%
      W5   |    72.5% |             32.0% |      60.0% |                1.5%
      W6   |    60.0% |             20.0% |      67.0% |                3.5%
      W7   |     9.5% |             11.5% |      68.0% |                7.0%
      W8   |    59.0% |              6.0% |      63.5% |               13.5%
      W9   |    72.5% |              2.5% |      54.5% |               23.0%
      W10  |    83.5% |              1.0% |      42.5% |               35.5%
      W11  |    91.0% |              0.5% |      30.5% |               50.0%
      
      Note: .epred: lower is better; y2: higher is better;
            11 groups, 1 individual each;
            Median is the posterior median change of each outcome;
            cells are posterior probabilities;
            joint shares do not sum to 100% (mixed results); 1 of 3 MIDs shown.

---

    Code
      print(cs$per_group_joint_long_labels$x)
    Output
      # Joint Individual Certainty (week, n = 1 per group)
      
      week           | Outcome |      Median [95% CrI] |    PD
      --------------------------------------------------------
      A very long... |  .epred | -7.00 [-12.76, -1.24] | 99.0%
      A very long... |      y2 |     4.00 [0.16, 7.84] | 97.5%
      B              |  .epred |    4.00 [-1.76, 9.76] | 91.0%
      B              |      y2 |   -3.00 [-6.84, 0.84] | 93.5%
      
      MID = 4.0 / 2.0
      
      week           | Joint PD | Joint improvement | Joint ROPE | Joint deterioration
      --------------------------------------------------------------------------------
      A very long... |    97.5% |             84.0% |      16.0% |                0.0%
      B              |    91.0% |              0.5% |      30.5% |               50.0%
      
      Note: .epred: lower is better; y2: higher is better;
            2 groups, 1 individual each;
            Median is the posterior median change of each outcome;
            cells are posterior probabilities;
            joint shares do not sum to 100% (mixed results).

---

    Code
      print(cs$per_group_fit_by$x)
    Output
      # Individual Certainty (time_weeks, n = 1 per group)
      
      MID = 4.0
      
      time_weeks |      Median [95% CrI] |    PD | Improvement |  ROPE | Deterioration
      --------------------------------------------------------------------------------
      W1         | -7.00 [-12.76, -1.24] | 99.0% |       84.0% | 16.0% |          0.0%
      W2         |   -1.50 [-7.26, 4.26] | 69.0% |       20.0% | 76.5% |          3.5%
      W3         |    4.00 [-1.76, 9.76] | 91.0% |        0.5% | 49.5% |         50.0%
      
      Note: lower is better; 3 groups, 1 individual each;
            Median is the posterior median change; cells are posterior probabilities.

---

    Code
      print(cs$per_group_long_by$x)
    Output
      # Individual Certainty (time_since_baseline_weeks, n = 1 per group)
      
      MID = 4.0
      
      Group |      Median [95% CrI] |    PD | Improv. |  ROPE | Deterior.
      -------------------------------------------------------------------
      W1    | -7.00 [-12.76, -1.24] | 99.0% |   84.0% | 16.0% |      0.0%
      W2    |   -1.50 [-7.26, 4.26] | 69.0% |   20.0% | 76.5% |      3.5%
      W3    |    4.00 [-1.76, 9.76] | 91.0% |    0.5% | 49.5% |     50.0%
      
      Note: lower is better; 3 groups, 1 individual each;
            Median is the posterior median change; cells are posterior probabilities.

# joint single-case print breaks only between fields

    Code
      print(x)
    Output
      # Joint Individual Certainty
      difference_in_generalized_anxiety_total: median change = -16.82,
          95% CrI [-28.42, -5.21], PD = 99.7%
      difference_in_athletic_strength_composite: median change = 4.73,
          95% CrI [-1.08, 10.53], PD = 94.3%
      Joint PD = 94.3%
      
      Probability         | MID = 10.0 / 3.0 | MID = 15.0 / 4.0
      ---------------------------------------------------------
      Joint improvement   |            71.7% |            59.7%
      Joint ROPE          |            12.0% |            37.7%
      Joint deterioration |             0.0% |             0.0%
      Evidence tier       |        Undecided |        Undecided
      
      Note: difference_in_generalized_anxiety_total: lower is better;
            difference_in_athletic_strength_composite: higher is better; 1 individual;
            cells are posterior probabilities;
            joint shares do not sum to 100% (mixed results).

# scenario groups are counted once in the cohort print

    Code
      print(x)
    Output
      # Cohort Certainty (scenario = Optimistic, n = 12)
      
      Proportion    |        MID = 10.0
      ---------------------------------
      Improvement   |  33.3 [8.3, 58.3]
      ROPE          | 41.7 [33.3, 41.7]
      Deterioration |  25.0 [0.0, 50.0]
      
      # Cohort Certainty (scenario = Pessimistic, n = 12)
      
      Proportion    |        MID = 10.0
      ---------------------------------
      Improvement   |  25.0 [8.3, 50.0]
      ROPE          | 41.7 [33.3, 41.7]
      Deterioration |  33.3 [8.3, 54.4]
      
      Note: lower is better; 12 individuals in 2 scenarios; 300 draws;
            cells are median [95% CrI], in %.

# ids shared by some groups are counted once, with a comma

    Code
      print(x)
    Output
      # Cohort Certainty (grp = A, n = 8)
      
      Proportion    |        MID = 10.0
      ---------------------------------
      Improvement   | 50.0 [12.5, 87.5]
      ROPE          | 50.0 [12.5, 62.5]
      Deterioration |   0.0 [0.0, 25.0]
      
      # Cohort Certainty (grp = B, n = 8)
      
      Proportion    |        MID = 10.0
      ---------------------------------
      Improvement   |   0.0 [0.0, 37.5]
      ROPE          | 62.5 [25.0, 62.5]
      Deterioration |  37.5 [0.0, 75.0]
      
      Note: lower is better; 12 individuals, 2 groups; 300 draws;
            cells are median [95% CrI], in %.

