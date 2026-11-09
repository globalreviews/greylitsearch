# =============================================================================
#  0. SETTINGS FOR THIS UPDATE              change these once, at the start of each update
#
#  Every other script reads these. You never need to run this file yourself.
#
#  Each update starts from a MASTER FILE: the list of websites to search and the documents
#  already known. At the end, 6_build_master.R makes the next master file, and the next
#  update starts from that one. Updates can happen whenever the team decides (yearly, every
#  two years ...): the only thing to change each time is below.
# =============================================================================

UPDATE_NAME <- "2026"            # a short name for this update, usually its year ("2028").
                                 # Two updates in one year? Use e.g. "2028b". It names the
                                 # folders and files of this update, so it must be new each time.
UPDATED_BY  <- "your name"       # who is doing it (written in the master file's Updates tab)

# Where this update starts from (a path from the toolkit folder):
#   your first update:   the master file template you filled in (Step 2), for example
#                        START_FROM <- "Master_start.xlsx"
#   every later update:  the master file the last update made, for example
#                        START_FROM <- "results/2026/Master_2026.xlsx"
#   our worked example:  "step1" = the starting lists in examples/prison-health-2026/step1_starting_lists
START_FROM <- "step1"
