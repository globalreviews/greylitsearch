# =============================================================================
#  0. SETTINGS FOR THIS UPDATE              change these at the start of each update
#
#  Every other script reads this file. You only edit it and save it: you never need to run it.
#
#  An "update" is one round of searching. Each update starts from a MASTER FILE (an Excel file
#  with the websites to search and the documents already known) and ends by making a new
#  master file (6_build_master.R). The next update starts from that new file.
#
#  WHAT TO WRITE BELOW - pick the situation you are in:
#
#  A. Just trying the toolkit (nothing of your own yet)
#       Leave everything as it is. START_FROM <- "step1" runs our worked example
#       (health in prisons, 2026), using the files in examples/prison-health-2026/.
#
#  B. Your FIRST search on your own topic
#       1. Open templates/Master file template.xlsx, fill in the Websites tab, and save it
#          under a new name in the templates folder, e.g. Master_start.xlsx.
#       2. Fill in your lists of search terms in input_lists/ (replace the rows marked REPLACE).
#       3. Below, write:
#            UPDATE_NAME <- "2027"                            (any short new name)
#            UPDATED_BY  <- "Your Name"
#            START_FROM  <- "templates/Master_start.xlsx"     (the file you saved in step 1)
#       4. Save this file, then run 1_check_setup.R: it shows which file it starts from.
#
#  C. A LATER update (you have done a search before)
#       Write a new UPDATE_NAME, and set START_FROM to the master file your last update made:
#            UPDATE_NAME <- "2028"
#            START_FROM  <- "results/2027/Master_2027.xlsx"
#
#  START_FROM is a path from the toolkit folder (the folder with GreyLitSearch.Rproj).
#  Use forward slashes / (also on Windows). A full path also works, e.g. "C:/Users/me/Master_start.xlsx".
#  Anything other than "step1" means: use MY master file and MY lists in input_lists/.
# =============================================================================

UPDATE_NAME <- "2026"            # a short name for this update, usually its year ("2028").
                                 # Two updates in one year? Use e.g. "2028b". It names this
                                 # update's folders and files, so it must be new each time.
UPDATED_BY  <- "your name"       # who is doing it (written in the master file's Updates tab)
START_FROM  <- "step1"           # "step1" = our worked example; otherwise the path to your master
                                 # file, e.g. "templates/Master_start.xlsx" (see A, B, C above)
