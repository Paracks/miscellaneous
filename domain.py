import time
import requests
import pandas as pd
from io import StringIO
import matplotlib.pyplot as plt
import matplotlib.patches as mpatches

# -----------------------------
# 1. UniProt IDs and Custom Names
# -----------------------------
proteins = {
    "P25294": "Sis1",
    "Q9VPY9": "CG5001",
    "Q24133": "DroJ1"
}

# -----------------------------
# 2. Download FASTA Sequences
# -----------------------------
fasta_seqs = []
for uid, name in proteins.items():
    url = f"https://rest.uniprot.org/uniprotkb/{uid}.fasta"
    response = requests.get(url)
    if response.ok:
        fasta_text = response.text.replace(uid, name)
        fasta_seqs.append(fasta_text)
    else:
        print(f"❌ Failed to fetch FASTA for {name}")

# Save the FASTA locally (optional)
with open("proteins.fasta", "w") as f:
    f.write("\n".join(fasta_seqs))

# -----------------------------
# 3. Submit to InterProScan
# -----------------------------
print("🚀 Submitting sequences to InterProScan...")
submit_response = requests.post(
    "https://www.ebi.ac.uk/Tools/services/rest/iprscan5/run",
    data={"email": "your.email@example.com", "sequence": "\n".join(fasta_seqs)}
)

if submit_response.status_code != 200:
    raise Exception("❌ Submission failed")

job_id = submit_response.text.strip()
print(f"✅ Job submitted. Job ID: {job_id}")

# -----------------------------
# 4. Poll for Job Completion
# -----------------------------
status_url = f"https://www.ebi.ac.uk/Tools/services/rest/iprscan5/status/{job_id}"
while True:
    status = requests.get(status_url).text
    print(f"⏳ Job status: {status}")
    if status == "FINISHED":
        break
    elif status in ("ERROR", "FAILURE"):
        raise Exception("❌ InterProScan job failed")
    time.sleep(10)

# -----------------------------
# 5. Download and Parse TSV Results
# -----------------------------
print("📥 Downloading result...")
result_url = f"https://www.ebi.ac.uk/Tools/services/rest/iprscan5/result/{job_id}/tsv"
tsv_result = requests.get(result_url).text

df = pd.read_csv(StringIO(tsv_result), sep="\t", header=None)
df = df[[0, 5, 6, 7]]  # Columns: protein, domain, start, end
df.columns = ["protein", "domain", "start", "end"]

# Fix protein ID mapping to friendly names
df["protein"] = df["protein"].str.extract(r'\|?([A-Z0-9]{6,})\|?')
df["protein"] = df["protein"].map(proteins)

# Drop incomplete rows and convert to integers
df = df.dropna(subset=["protein", "domain", "start", "end"])
df["start"] = pd.to_numeric(df["start"], errors="coerce").astype(int)
df["end"] = pd.to_numeric(df["end"], errors="coerce").astype(int)

print("All domain names (raw, with repr to show whitespace):")
print([repr(x) for x in df["domain"].unique()])



# -----------------------------
# 6. Domain Type Classification by Substring Matching
# -----------------------------
def classify_domain(name):
    s = str(name).lower().replace(" ", "").replace("_", "").replace("-", "")
    if "dnaj" in s or "DnaJ_domain" in s or "Chaperone J-domain" in s:
        return "J domain"
    if any(x in s for x in ["gfrich", "gmrich", "glycine", "phenylalanine"]):
        return "GF/GM-rich"
    if any(x in s for x in ["DnaJ_C", "cterminal", "cdomain"]):
        return "CTD"
    return None


# Apply classifier
df['domain_type'] = df['domain'].apply(classify_domain)

# Debug rows that fail to match any class
unmatched = df[df['domain_type'].isna()]
print("Unmatched domain names:")
print(unmatched['domain'].tolist())

# Keep only matched rows
df = df.dropna(subset=['domain_type'])
print("Domain types after mapping:", df['domain_type'].unique())
print("Rows after filtering:", len(df))

df['domain_type'] = df['domain'].apply(classify_domain)
unmatched = df[df['domain_type'].isna()]
print("Unmatched domain annotations:")
print(unmatched['domain'].tolist())
df = df.dropna(subset=['domain_type'])
if df.empty:
    raise ValueError("No domains found after filtering! Check domain extraction or inputs.")


# Keep only the longest span per (protein, domain_type)
df["span"] = df["end"] - df["start"]
df = df.sort_values("span", ascending=False).drop_duplicates(subset=["protein", "domain_type"])

# -----------------------------
# 7. Plot Domain Map
# -----------------------------
protein_order = list(proteins.values())
protein_to_y = {name: i for i, name in enumerate(reversed(protein_order), start=1)}

domain_colors = {
    "J domain": "#1976d2",
    "GF/GM-rich": "#ffa000",
    "CTD": "#388e3c"
}

fig, ax = plt.subplots(figsize=(12, 5))

for _, row in df.iterrows():
    y = protein_to_y[row["protein"]]
    domain_short = row["domain_type"]
    rect = mpatches.Rectangle(
        (row["start"], y - 0.2),
        row["end"] - row["start"],
        0.4,
        facecolor=domain_colors[domain_short],
        edgecolor="black"
    )
    ax.add_patch(rect)
    ax.text(
        (row["start"] + row["end"]) / 2,
        y + 0.25,
        domain_short,
        ha='center',
        va='bottom',
        fontsize=12,
        color=domain_colors[domain_short],
        fontweight='bold'
    )

ax.set_yticks(list(protein_to_y.values()))
ax.set_yticklabels(list(protein_to_y.keys()))
ax.set_xlabel("Residue Position")
ax.set_title("Protein Domain Architecture (J domain, GF/GM linker, CTD)")
ax.set_ylim(0, len(protein_order) + 1)

xmax = df['end'].max() if not df.empty else 400
ax.set_xlim(left=0, right=xmax + 20)

ax.legend([mpatches.Patch(color=color, label=lab) for lab, color in domain_colors.items()],
          domain_colors.keys(), loc="upper right", frameon=False)

plt.tight_layout()
plt.savefig("interproscan_domain_map_clean.png", dpi=300)
plt.show()
