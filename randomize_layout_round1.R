setwd(r"(C:\Users\dijks182\OneDrive - Wageningen University & Research\PhD\Experiments\low_p_G7_25_4)")

layout <- read.table("room_layout.txt", header=TRUE, sep="\t")
serriolas <- read.table("serriolas.txt", header=TRUE, sep="\t")
extra_acc <- read.table("extra_accessions.txt", header=TRUE, sep="\t")

# Mark edge positions as extra column
layout$ON_EDGE <- layout$TABLE == 1 & layout$COL == "A" |
  layout$TABLE == 2 & layout$COL == "F" |
  layout$ROW == 1 |
  layout$ROW == 30 | 
  layout$TABLE == 3 & layout$COL %in% c("A", "F")

# Mark extra accession positions as extra column
layout$EXTRA_ACC <- layout$ROW %in% c(29, 30) |
  layout$ROW == 28 & layout$COL %in% c("A", "B", "C")

# Permute serriola edge plants and fill them in
set.seed(1)
layout[
  layout$EXTRA_ACC == FALSE & layout$ON_EDGE,
  "LK_ID"
] <- sample(
  serriolas$LKID, 
  size = sum(layout$ON_EDGE[layout$EXTRA_ACC == FALSE])
  )

for (table in unique(layout$TABLE)) {
  set.seed(table)
  # Permute extra accessions per table and fill them in
  layout[
    layout$TABLE == table & layout$EXTRA_ACC,
    "LK_ID"
  ] <- sample(extra_acc$LKID)
  # Find table missing ids
  sown <- na.omit(layout[
    layout$TABLE == table & layout$EXTRA_ACC == FALSE,
    "LK_ID"
  ])
  missing <- setdiff(serriolas$LKID, sown)
  # Permute missing serriolas per table and fill them in
  layout[
    layout$TABLE == table & layout$EXTRA_ACC == FALSE & layout$ON_EDGE == FALSE,
    "LK_ID"
  ] <- sample(missing)
}

layout$PLANT_ID <- paste(
  layout$LK_ID, layout$TREATMENT, layout$ROW, layout$COL, layout$TABLE, 
  layout$EXP_ID, sep = "_"
)

write.table(layout, "randomized_layout_exp1.txt", row.names = FALSE, 
            quote = FALSE)
