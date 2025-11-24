# --------------------------
# Step 1: Load required packages
# --------------------------
packs <- c("bio3d", "httr", "ggplot2", "gggenes", "dplyr", "grid")
new <- packs[!packs %in% installed.packages()[, "Package"]]
if (length(new)) install.packages(new, dependencies = TRUE)
lapply(packs, library, character.only = TRUE)

# --------------------------
# Step 2: Define UniProt IDs and protein labels
# --------------------------
proteins <- c(
  "P25294"     = "Sis1",
  "Q9VPY9"     = "CG5001",
  "Q9W083"     = "CG12020",
  "A0A3Q7YHX5" = "CG2887",
  "Q24133"     = "DroJ1"
)

dir.create("alphafold_pdbs", showWarnings = FALSE)

# --------------------------
# Step 3: Extract high-confidence domain-like blocks from AlphaFold PDB
#         (pLDDT stored in B-factor; threshold and min_length configurable)
# --------------------------
get_domains_from_alphafold <- function(uniprot_id, label, threshold = 70, min_length = 30) {
  url  <- paste0("https://alphafold.ebi.ac.uk/files/AF-", uniprot_id, "-F1-model_v4.pdb")
  dest <- file.path("alphafold_pdbs", paste0(uniprot_id, ".pdb"))
  
  if (!file.exists(dest)) {
    message("📥 Downloading AlphaFold PDB for ", label, " (", uniprot_id, ") ...")
    resp <- httr::GET(url, httr::write_disk(dest, overwrite = TRUE))
    if (httr::status_code(resp) >= 300) {
      warning("Could not download PDB for ", label, " (", uniprot_id, "). Skipping.")
      return(NULL)
    }
  }
  
  pdb <- tryCatch(bio3d::read.pdb(dest), error = function(e) NULL)
  if (is.null(pdb)) {
    warning("Failed to read PDB for ", label, ". Skipping.")
    return(NULL)
  }
  
  # Use only C-alpha atoms to get residue-level pLDDT
  sel_calpha <- pdb$calpha
  if (all(!sel_calpha)) {
    warning("No C-alpha records for ", label, ". Skipping.")
    return(NULL)
  }
  
  b_factors <- pdb$atom$b[sel_calpha]    # pLDDT values (0-100)
  resno     <- pdb$atom$resno[sel_calpha]
  
  # Identify contiguous runs with pLDDT >= threshold
  high_conf <- b_factors >= threshold
  runs <- rle(high_conf)
  
  out <- list()
  start_idx <- 1
  domain_count <- 1
  for (i in seq_along(runs$lengths)) {
    end_idx <- start_idx + runs$lengths[i] - 1
    if (isTRUE(runs$values[i])) {
      # This run is high-confidence; check its residue length by resno difference
      run_len <- resno[end_idx] - resno[start_idx] + 1
      if (run_len >= min_length) {
        out[[length(out) + 1]] <- data.frame(
          protein = label,
          domain  = paste0("Domain_", domain_count),
          start   = resno[start_idx],
          end     = resno[end_idx],
          stringsAsFactors = FALSE
        )
        domain_count <- domain_count + 1
      }
    }
    start_idx <- end_idx + 1
  }
  
  if (length(out)) dplyr::bind_rows(out) else NULL
}

# --------------------------
# Step 4: Extract domains for all proteins
# --------------------------
all_domains <- dplyr::bind_rows(
  lapply(names(proteins), function(id) {
    get_domains_from_alphafold(id, proteins[[id]])
  })
)

if (is.null(all_domains) || nrow(all_domains) == 0) {
  stop("No domains were detected at the chosen pLDDT threshold and min_length. ",
       "Try lowering 'threshold' or 'min_length' in get_domains_from_alphafold().")
}

# Clean up and add a nice label that includes exact residue numbers
all_domains <- all_domains %>%
  dplyr::mutate(
    domain_label = paste0(domain, " (", start, "-", end, ")")
  )

# --------------------------
# Step 5: Build data for residue-number annotations
# --------------------------
start_labels <- all_domains %>%
  dplyr::transmute(protein, x = start, y = protein, lab = as.character(start), where = "start")

end_labels <- all_domains %>%
  dplyr::transmute(protein, x = end, y = protein, lab = as.character(end), where = "end")

res_labels <- dplyr::bind_rows(start_labels, end_labels)

# --------------------------
# Step 6: Plot domain maps with exact residue numbers
# --------------------------
p <- ggplot(all_domains, aes(xmin = start, xmax = end, y = protein, fill = domain, label = domain_label)) +
  gggenes::geom_gene_arrow(arrowhead_width = grid::unit(0.05, "npc"), colour = "black") +
  gggenes::geom_gene_label(align = "centre", colour = "white", size = 3, fontface = "bold") +
  # Residue numbers at the exact ends of each block
  geom_text(
    data = res_labels %>% dplyr::filter(where == "start"),
    aes(x = x, y = protein, label = lab),
    inherit.aes = FALSE,
    position = position_nudge(y = 0.28),
    size = 3
  ) +
  geom_text(
    data = res_labels %>% dplyr::filter(where == "end"),
    aes(x = x, y = protein, label = lab),
    inherit.aes = FALSE,
    position = position_nudge(y = -0.28),
    size = 3
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = "AlphaFold‑inferred Structured Domains (pLDDT ≥ 70) with Exact Residue Ends",
    x = "Residue Position",
    y = "Protein"
  ) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(p)

# --------------------------
# Optional: Save to file
# --------------------------
ggplot2::ggsave("AlphaFold_Domain_Map_with_Residue_Numbers.png", plot = p, width = 11, height = 6, dpi = 300)
