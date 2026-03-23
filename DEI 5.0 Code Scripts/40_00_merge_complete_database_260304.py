import os
import pandas as pd
import numpy as np
from datetime import datetime

# ============================================================
# Merge all formatted indicator Excel files into one merged_all
# ============================================================

# -----------------------------
# Paths (robust to CWD)
# -----------------------------
BASE_DIR = os.path.dirname(os.path.abspath(__file__))          # .../DEI 5.0 Code Scripts
PROJECT_DIR = os.path.abspath(os.path.join(BASE_DIR, ".."))    # .../DEI 5.0 Generation

PATH_DATA = os.path.join(PROJECT_DIR, "DEI 5.0 Data")
PATH_FORMATTED = os.path.join(PATH_DATA, "Formatted")

# Output (keep it inside project)
today_str = datetime.today().strftime('%y%m%d')  # Format: yymmdd
OUT_FILE = os.path.join(os.path.join(PROJECT_DIR, "DEI 5.0 Config"), f"merged_all_year_ind_latest_{today_str}.xlsx")

print("CWD:", os.getcwd())
print("BASE_DIR:", BASE_DIR)
print("PROJECT_DIR:", PROJECT_DIR)
print("PATH_FORMATTED:", PATH_FORMATTED)
print("Exists PATH_FORMATTED?:", os.path.exists(PATH_FORMATTED))

if not os.path.exists(PATH_FORMATTED):
    raise FileNotFoundError(f"Formatted folder not found: {PATH_FORMATTED}")

# -----------------------------
# Collect ALL Excel files under Formatted (recursive)
# -----------------------------
data_files = []
for subfolder, _, files in os.walk(PATH_FORMATTED):
    for fn in files:
        # keep only real Excel files; skip temp lock files
        if fn.lower().endswith((".xlsx", ".xls")) and not fn.startswith("~$"):
            data_files.append(os.path.join(subfolder, fn))

data_files = sorted(data_files)

print(f"Found {len(data_files)} Excel files under: {PATH_FORMATTED}")
for f in data_files[:15]:
    print(" -", os.path.basename(f))

if not data_files:
    raise FileNotFoundError(f"No Excel files found under: {PATH_FORMATTED}")

# -----------------------------
# Merge loop
# -----------------------------
merged_df = None
bad_files = []
skipped_files = []

for file in data_files:
    try:
        df = pd.read_excel(file, engine="openpyxl")

        # Standardize column name if present
        if "Country Name" in df.columns:
            df = df.rename(columns={"Country Name": "CountryName"})

        # Keep earlier behavior: drop CountryName if it exists
        if "CountryName" in df.columns:
            df = df.drop(columns=["CountryName"])

        # Require Country + Year to merge
        if "Country" not in df.columns or "Year" not in df.columns:
            skipped_files.append((file, "missing Country/Year"))
            continue

        # Fix known string issues
        df["Country"] = df["Country"].replace({"Kosovo": "XKX", "TÃ¼rkiye": "TUR"})

        # Drop missing/invalid country codes
        df = df.dropna(subset=["Country"])
        df["Country"] = df["Country"].astype(str).str.strip()

        # Keep only ISO3-like codes (length 3)
        df = df[df["Country"].str.len() == 3]

        # Warn if Unnamed columns exist (usually bad exports)
        unnamed_cols = [c for c in df.columns if "Unnamed" in str(c)]
        if unnamed_cols:
            print(f"WARNING: Unnamed columns in {os.path.basename(file)} -> {unnamed_cols}")

        # Merge
        if merged_df is None:
            merged_df = df
        else:
            merged_df = pd.merge(merged_df, df, on=["Country", "Year"], how="outer")

    except Exception as e:
        bad_files.append((file, str(e)))
        print(f"ERROR reading/merging: {file}\n  -> {e}")

if merged_df is None:
    raise RuntimeError(
        "No files were merged. Most likely every file was skipped due to missing Country/Year."
    )

# -----------------------------
# Post-merge cleanup (kept close to your earlier code)
# -----------------------------
# Drop known-problem columns IF they exist (safe)
columns_to_drop = [
    "Account (% age 15+)",
    "Mobile download speeds",
]
merged_df = merged_df.drop(columns=[c for c in columns_to_drop if c in merged_df.columns], errors="ignore")

# Remove weird codes (from your earlier logic)
merged_df = merged_df[~merged_df["Country"].isin(["-99", "XKK"])]

# If there are duplicate rows per Country-Year, drop them
# NOTE: This can hide issues; keep consistent with earlier script
merged_df = merged_df.drop_duplicates(subset=["Country", "Year"])

# Year filter (adjust if needed)
start_year = 2008
end_year = 2025
merged_df = merged_df[merged_df["Year"].between(start_year, end_year)]

# Convert numeric columns from 3rd onward
merged_df.iloc[:, 2:] = merged_df.iloc[:, 2:].apply(pd.to_numeric, errors="coerce")

# Replace inf with NaN
merged_df.replace([np.inf, -np.inf], np.nan, inplace=True)

# -----------------------------
# Write output
# -----------------------------
os.makedirs(os.path.dirname(OUT_FILE), exist_ok=True)
merged_df.to_excel(OUT_FILE, index=False)

print("\nDONE.")
print("Merged shape:", merged_df.shape)
print("Output written to:", OUT_FILE)

if skipped_files:
    print(f"\nSkipped {len(skipped_files)} files (missing Country/Year). First 20:")
    for f, why in skipped_files[:20]:
        print(" -", os.path.basename(f), "::", why)

if bad_files:
    print(f"\nFailed {len(bad_files)} files. First 20:")
    for f, err in bad_files[:20]:
        print(" -", os.path.basename(f), "::", err)