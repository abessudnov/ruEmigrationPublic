###############################################################################
# employment_grouping_5b.py
#
# Step 5b in the data pipeline. Builds three simpler employment variables from
# the wave-10 (2021, pre-war) answers on occupation, industry and type of
# employer, for use in descriptive tables and figures:
#   isco_group_wave10      occupation (ISCO-08), one group per major group,
#                          with professionals split into sub-groups;
#   industry_group_wave10  seven hand-picked industries plus "Other";
#   sector_wave10          private / state / self-employed.
#
# Usage (from the project root; needs numpy and pandas only):
#   Rscript variable_recoding_5.R      # first pass
#   python3 employment_grouping_5b.py  # this script
#   Rscript variable_recoding_5.R      # second pass merges the groupings
#
# Input:  data_cleaned/df_migration_recoded.csv
# Output: data_cleaned/employment_group_wave10_mapping.csv
#           one row per respondent: idstud,
#           isco_group_wave10, isco_group_emigration_rate,
#           industry_group_wave10, industry_group_emigration_rate,
#           sector_wave10, sector_emigration_rate
#         results/employment_groups_wave10.csv
#           one row per group of each grouping: classification, group, n,
#           n_emigrants, emigration_rate (unweighted, analysis sample)
#         results/session_info_script5b.txt
#           Python and library versions used for this run
###############################################################################
#
# =============================================================================
# GUIDE FOR READERS (written for R users who do not use Python much)
# =============================================================================
# Purpose. Wave 10 records occupation (a four-digit ISCO-08 code assigned by
# isco_coding_4.py), industry (about 30 categories) and type of employer
# (about 10). Cross-tabulating emigration against that many categories gives
# many tiny cells. This script builds three groupings with a manageable
# number of categories and stores, for each, the emigration rate of the
# group.
#
# How each grouping is formed, and what that implies for its use:
#
#   1. isco_group_wave10. Every ISCO major group (first digit: managers,
#      professionals, technicians, ...) is one group. Professionals, the
#      largest and most varied major group, are split further: their
#      sub-groups are put in order of emigration rate and cut into bands of
#      at least 100 people. Because that ordering uses the outcome, this
#      variable is suitable for describing the data but NOT as a predictor of
#      emigration in a model fitted to the same data (it would overstate how
#      well occupation predicts). The machine-learning analysis therefore
#      does not use it and takes two-digit ISCO codes instead.
#
#   2. industry_group_wave10. A fixed, hand-picked list of seven industries
#      is kept (KEEP_INDUSTRIES below); all others become "Other". No
#      algorithm is involved, but the list was chosen partly because those
#      industries had high or low emigration rates, so the same caution
#      applies and the machine-learning analysis does not use it either.
#
#   3. sector_wave10. Fixed rules on the type of employer and on
#      self-employment (classify_sector() below). The outcome plays no part.
#
# The emigration rates saved with each grouping are UNWEIGHTED shares of
# emigrants in the analysis sample (people in Russia in 2021 whose 2022-23
# status is known and who have a wave-12 weight).
#
# History. Until November 2026 this script also built a fourth variable,
# employment_group_wave10, from a decision tree (scikit-learn). It was used
# nowhere in the paper or the reports and was formed with the outcome, so it
# was removed; the earlier version is in the git history.
#
# Steps, in order:
#   1. Load the recoded data.
#   2. ISCO grouping.
#   3. Industry grouping.
#   4. Sector grouping.
#   5. Save the mapping file, the group tables and the library versions.
#
# Python notes for R users:
#   df["col"]               a column (like df$col)
#   df.groupby("g").agg(n=("y", "count"), rate=("y", "mean"))
#                           like group_by(g) |> summarise(n = sum(!is.na(y)),
#                           rate = mean(y))
#   .map(dictionary)        recode values through a lookup table (like
#                           recode() or a named-vector lookup in R)
#   lambda x: ...           a small unnamed function, like \(x) ... in R
#   .apply(f)               apply f to every element (like sapply/map)
#   df.loc[condition, "col"] = value
#                           assign to rows meeting a condition (like
#                           df$col[condition] <- value)
#   .values                 the underlying array of a column, without labels
#   NumPy arrays (np.)      fast numeric vectors/matrices, like R vectors
# =============================================================================

import io
import os
import platform
import numpy as np    # numeric arrays and maths (log, infinity, etc.)
import pandas as pd   # data frames

# ── Load data ────────────────────────────────────────────────────────────────
# The CSV is UTF-8 but contains a few broken byte sequences from SPSS export.
# Read raw bytes and decode with errors='replace' before passing to pandas.

with open("data_cleaned/df_migration_recoded.csv", "rb") as f:
    text = f.read().decode("utf-8", errors="replace")
df = pd.read_csv(io.StringIO(text), low_memory=False)
print(f"Loaded {len(df)} rows x {df.shape[1]} columns")

# ── Constants ────────────────────────────────────────────────────────────────
# MIN_GROUP_SIZE: the smallest number of people a group of professionals may
#   have (smaller bands would give unstable emigration rates).
# TARGET_GROUPS: the approximate number of occupation groups aimed at; it
#   only decides how many bands the professionals are cut into.
MIN_GROUP_SIZE = 100
TARGET_GROUPS = 10

###############################################################################
# ISCO-ONLY CLASSIFICATION
#
# A grouping variable based solely on ISCO-08 occupation codes. Codes from
# different 1-digit major groups are never combined.
#
# In plain terms, what the code below does:
#   1. Give every person an "adaptive" occupation code: 3-digit for large
#      2-digit groups (>= 200 people, so there is room to separate e.g.
#      software developers from database professionals), 2-digit otherwise;
#      codes with < 50 people are folded back into their 1-digit major group
#      (written "2xx", "5xx", ...).
#   2. Compute the (unweighted) emigration rate of every adaptive code.
#   3. Decide how many output groups each ISCO major group may have.
#   4. As implemented, only Professionals (major group 2) are actually split
#      into several groups (by emigration rate, highest first, each >= 100
#      people). Every other major group becomes a single group
#      "ISCO k: <major group name>". No "Other" group is created in practice:
#      even small major groups get their own 1-digit label.
#   5. "missing" -> "No ISCO data" (set to NA later in variable_recoding_5.R).
###############################################################################

print("\n\n" + "=" * 70)
print("ISCO-ONLY CLASSIFICATION")
print("=" * 70)

# ── Compute emigration rates per ISCO 2-digit code ───────────────────────────

isco_raw = pd.to_numeric(df["isco08_code_wave10"], errors="coerce")
df["isco_2digit"] = isco_raw.apply(
    lambda x: str(int(x // 100)).zfill(2) if pd.notna(x) and x >= 100 else "missing"
)

# For 2-digit groups with >= 200 obs in the analysis sample, try 3-digit
mask_isco = df["emigrant_2022_or_2023"].notna() & df["jcompweight_norm12"].notna()
df_isco = df[mask_isco].copy()

counts_2d = df_isco["isco_2digit"].value_counts()
large_2d = [g for g in counts_2d[counts_2d >= 200].index if g != "missing"]

# Build adaptive code: 3-digit for large groups, 2-digit otherwise
def make_adaptive_code(code_raw, code_2d):
    """Return a 3-digit code string (e.g. "251") if the person's 2-digit group
    is large, otherwise the 2-digit code; "missing" if no usable code."""
    if code_2d in large_2d:
        if pd.isna(code_raw) or code_raw <= 0:
            return "missing"
        return str(int(code_raw) // 10).zfill(3)
    return code_2d

df["isco_adaptive"] = [make_adaptive_code(c, d)
                       for c, d in zip(isco_raw, df["isco_2digit"])]
# The same column is copied into df_isco (the analysis-sample copy) so that
# counts and rates below are computed on the analysis sample only. This
# copy-back step is repeated after each change to df.
df_isco["isco_adaptive"] = df.loc[mask_isco, "isco_adaptive"].values

# Collapse codes with < 50 obs in analysis sample to 1-digit
counts_adap = df_isco["isco_adaptive"].value_counts()
small_codes = [c for c in counts_adap[counts_adap < 50].index if c != "missing"]
df["isco_adaptive"] = df["isco_adaptive"].apply(
    lambda x: x[0] + "xx" if x in small_codes else x
)
df_isco["isco_adaptive"] = df.loc[mask_isco, "isco_adaptive"].values

print(f"Adaptive ISCO codes: {df_isco['isco_adaptive'].nunique()} unique values")
print(f"2-digit groups expanded to 3-digit: {large_2d}")

# ── Compute weighted emigration rate per code ────────────────────────────────
# NB: despite the heading, these are unweighted rates: "mean" of the 0/1
# outcome within each code, ignoring jcompweight_norm12.

code_stats = df_isco.groupby("isco_adaptive").agg(
    n=("emigrant_2022_or_2023", "count"),
    n_emigrants=("emigrant_2022_or_2023", "sum"),
    emigration_rate=("emigrant_2022_or_2023", "mean")
).sort_values("emigration_rate", ascending=False)

print("\nEmigration rates by adaptive ISCO code:")
print(code_stats.to_string())

# ── Group codes into 10 categories, respecting 1-digit boundaries ────────────
# Strategy: sort all codes by emigration rate within their major group.
# Assign each code to a group, ensuring:
#   1. No group mixes codes from different 1-digit major groups
#   2. Each group has >= MIN_GROUP_SIZE observations
#   3. Target ~10 groups total
# Residual codes that can't form their own group → "Other"

# Extract major group for each code
code_stats["major"] = code_stats.index.map(
    lambda x: x[0] if x != "missing" else "missing"
)

# Separate missing
missing_n = code_stats.loc["missing", "n"] if "missing" in code_stats.index else 0

# For each major group, decide how many categories it warrants
# based on total N and variation in emigration rates
major_group_summary = code_stats[code_stats["major"] != "missing"].groupby("major").agg(
    total_n=("n", "sum"),
    n_codes=("n", "count"),
    rate_range=("emigration_rate", lambda x: x.max() - x.min()),
    max_rate=("emigration_rate", "max"),
    min_rate=("emigration_rate", "min")
).sort_values("max_rate", ascending=False)

print("\n\nMajor group summary:")
print(major_group_summary.to_string())

# Allocation: give more slots to major groups with higher rate variation and size
# Reserve 1 slot for "No ISCO data" and 1 for "Other" (residual)
available_slots = TARGET_GROUPS - 1  # 1 for "No ISCO data"
# At minimum each major group that has enough data gets 1 slot

# Score each major group: rate_range * log(total_n)
# A major group is a good candidate for splitting if its codes differ a lot
# in emigration rate (rate_range = highest minus lowest rate) AND it is
# large. log1p(n) = log(1 + n) dampens the size effect so very large groups
# do not dominate. The score only orders groups for the extra slots.
major_group_summary["score"] = (
    major_group_summary["rate_range"] * np.log1p(major_group_summary["total_n"])
)

# Allocate slots proportionally to score, min 1 per qualifying major group
qualifying = major_group_summary[major_group_summary["total_n"] >= MIN_GROUP_SIZE]
if len(qualifying) >= available_slots:
    # Each qualifying major group gets 1 slot; largest groups may remain unsplit
    slot_allocation = {m: 1 for m in qualifying.index}
else:
    # Start with 1 each, distribute remainder by score
    slot_allocation = {m: 1 for m in qualifying.index}
    remaining = available_slots - len(qualifying)
    # Give extra slots to top-scoring groups (max 3 per group)
    scores = qualifying["score"].sort_values(ascending=False)
    for major in scores.index:
        if remaining <= 0:
            break
        # Can this major group actually use more slots?
        major_codes = code_stats[(code_stats["major"] == major)]
        max_possible = min(3, len(major_codes))
        extra = min(max_possible - 1, remaining)
        if extra > 0:
            slot_allocation[major] += extra
            remaining -= extra

print(f"\nSlot allocation (target {TARGET_GROUPS} groups):")

# ── Build groups within each major group ─────────────────────────────────────
# For major groups with 1 slot: all codes → one group
# For major groups with 2+ slots: split by emigration rate (high vs low)
# (As noted above, the assignment loop further down only uses the slot
# numbers for major group 2; other groups get one group regardless.)
#
# The three dictionaries below are just English names for ISCO codes at the
# 2-, 3- and 1-digit levels, used to build readable group labels.

ISCO_2DIGIT_LABELS_FULL = {
    "01": "armed forces officers", "02": "armed forces NCOs",
    "03": "armed forces other ranks",
    "11": "chief executives", "12": "admin/commercial managers",
    "13": "production managers", "14": "hospitality/retail managers",
    "21": "science/engineering prof.", "22": "health professionals",
    "23": "teaching professionals", "24": "business/admin prof.",
    "25": "ICT professionals", "26": "legal/social/cultural prof.",
    "31": "science/engineering tech.", "32": "health technicians",
    "33": "business/admin technicians", "34": "legal/social/cultural tech.",
    "35": "ICT technicians",
    "41": "general clerks", "42": "customer services clerks",
    "43": "numerical clerks", "44": "other clerks",
    "51": "personal service workers", "52": "sales workers",
    "53": "care workers", "54": "protective services",
    "61": "market farmers", "62": "subsistence farmers",
    "71": "building trades", "72": "metal/machinery trades",
    "73": "handicraft/printing", "74": "electrical trades",
    "75": "food/garment trades",
    "81": "stationary plant operators", "82": "assemblers",
    "83": "drivers/mobile operators",
    "91": "cleaners/helpers", "92": "agricultural labourers",
    "93": "mining/construction labourers", "94": "food prep. helpers",
    "95": "street services", "96": "refuse/other elementary",
}

ISCO_3DIGIT_LABELS_FULL = {
    "214": "engineering prof. (excl. electro)", "216": "architects/designers",
    "215": "electrotechnology engineers", "211": "physical/earth scientists",
    "212": "mathematicians/statisticians", "213": "life scientists",
    "221": "medical doctors", "222": "nursing/midwifery",
    "226": "other health professionals",
    "231": "university lecturers", "232": "vocational teachers",
    "233": "secondary teachers", "234": "primary teachers",
    "235": "other teaching prof.",
    "241": "finance professionals", "242": "admin professionals",
    "243": "sales/marketing prof.",
    "251": "software developers", "252": "database/network prof.",
    "261": "lawyers", "262": "librarians/archivists",
    "263": "social scientists", "264": "authors/journalists",
    "265": "creative/performing artists",
    "331": "financial technicians", "332": "sales agents",
    "333": "business services agents", "334": "admin secretaries",
    "335": "regulatory govt clerks",
    "522": "shop salespersons", "523": "cashiers", "524": "other sales workers",
    "832": "car/van drivers", "834": "mobile plant operators",
}

ISCO_1DIGIT_LABELS_FULL = {
    "0": "armed forces", "1": "managers", "2": "professionals",
    "3": "technicians/associates", "4": "clerks",
    "5": "service/sales workers", "6": "agriculture/forestry",
    "7": "craft/trade workers", "8": "plant/machine operators",
    "9": "elementary occupations",
}


for m, s in sorted(slot_allocation.items()):
    print(f"  Major {m} ({ISCO_1DIGIT_LABELS_FULL.get(m, '?')}): {s} slot(s)")


def code_label(code):
    """Return human-readable label for an adaptive ISCO code."""
    if code == "missing":
        return "no ISCO data"
    if code.endswith("xx"):
        return ISCO_1DIGIT_LABELS_FULL.get(code[0], code)
    if len(code) == 3:
        return ISCO_3DIGIT_LABELS_FULL.get(code, f"ISCO {code}")
    if len(code) == 2:
        return ISCO_2DIGIT_LABELS_FULL.get(code, f"ISCO {code}")
    return code


def make_group_label(codes_in_group, major):
    """Create a label like 'ISCO 24,25: business/admin, ICT professionals'."""
    # Get 2-digit prefixes for the code range display
    two_digits = sorted(set(c[:2] for c in codes_in_group if not c.endswith("xx")))
    if any(c.endswith("xx") for c in codes_in_group):
        two_digits.append(major + "x")
        two_digits = sorted(set(two_digits))

    # Code range string
    if len(two_digits) == 1:
        code_str = two_digits[0]
    elif len(two_digits) <= 3:
        code_str = ",".join(two_digits)
    else:
        code_str = f"{two_digits[0]}-{two_digits[-1]}"

    # Description: top 2 codes by N
    code_n = [(c, code_stats.loc[c, "n"]) for c in codes_in_group
              if c in code_stats.index]
    code_n.sort(key=lambda x: -x[1])
    desc_parts = [code_label(c) for c, _ in code_n[:2]]

    return f"ISCO {code_str}: {', '.join(desc_parts)}"


# Assign each code to a group.
# Professionals (ISCO major group 2) are split into sub-groups by emigration
# rate using the multi-slot algorithm; all other qualifying major groups are
# coded at the 1-digit ISCO level (one group per major group).
isco_group_assignments = {}  # code → group_label
other_codes = []  # codes that go into "Other"

for major, n_slots in slot_allocation.items():
    major_codes_df = code_stats[code_stats["major"] == major].sort_values(
        "emigration_rate", ascending=False
    )
    codes_list = list(major_codes_df.index)

    if major != "2":
        # Non-professional major groups: single 1-digit label
        label = f"ISCO {major}: {ISCO_1DIGIT_LABELS_FULL.get(major, major)}"
        for c in codes_list:
            isco_group_assignments[c] = label
    else:
        # Professionals (ISCO 2): split into sub-groups by emigration rate
        # Use greedy: assign codes from highest rate, accumulating until
        # we have enough for MIN_GROUP_SIZE, then start next group
        # In words: go down the professional codes from the highest
        # emigration rate to the lowest, adding each code to the current
        # group. Close the group and start a new one when (a) it has >= 100
        # people, (b) there are slots left, and (c) the codes still to come
        # contain enough people (>= 100 per remaining slot) to fill the
        # remaining groups. Whatever is left forms the last group. Each
        # resulting group is a band of similar emigration rates, e.g.
        # "ISCO 24,25: business/admin, ICT prof.".
        groups = []
        current_group = []
        current_n = 0

        for code in codes_list:
            current_group.append(code)
            current_n += major_codes_df.loc[code, "n"]

            # Check if we have enough for a group and still have slots left
            remaining_codes = codes_list[codes_list.index(code) + 1:]
            remaining_n = major_codes_df.loc[remaining_codes, "n"].sum() if remaining_codes else 0
            slots_left = n_slots - len(groups) - 1

            if (current_n >= MIN_GROUP_SIZE and slots_left > 0 and
                    remaining_n >= MIN_GROUP_SIZE * slots_left):
                groups.append(current_group)
                current_group = []
                current_n = 0

        # Last group gets remaining codes
        if current_group:
            groups.append(current_group)

        # If we ended up with fewer groups than slots, that's fine
        for grp_codes in groups:
            label = make_group_label(grp_codes, major)
            for c in grp_codes:
                isco_group_assignments[c] = label

# Codes from non-qualifying major groups → 1-digit ISCO label.
# These groups (e.g. armed forces ISCO 0, agriculture ISCO 6, elementary
# occupations ISCO 9) are too small to qualify for the slot algorithm but
# are given their own 1-digit label for transparency.
for code in code_stats.index:
    if code not in isco_group_assignments and code != "missing":
        major = code[0]
        label = f"ISCO {major}: {ISCO_1DIGIT_LABELS_FULL.get(major, major)}"
        isco_group_assignments[code] = label

# "missing" → "No ISCO data"
isco_group_assignments["missing"] = "No ISCO data"

# ── Assign groups to the dataset ─────────────────────────────────────────────

df["isco_group_wave10"] = df["isco_adaptive"].map(isco_group_assignments)
df_isco["isco_group_wave10"] = df.loc[mask_isco, "isco_group_wave10"].values

# Compute group stats
isco_group_stats = df_isco.groupby("isco_group_wave10").agg(
    n=("emigrant_2022_or_2023", "count"),
    n_emigrants=("emigrant_2022_or_2023", "sum"),
    emigration_rate=("emigrant_2022_or_2023", "mean")
).sort_values("emigration_rate", ascending=False)

# Print results
print("\n" + "=" * 60)
print("ISCO-ONLY GROUPS (ordered by emigration rate)")
print("=" * 60)
print(f"{'Group':<60} {'N':>5} {'Emigrants':>9} {'Rate':>7}")
print("-" * 83)

for label in isco_group_stats.index:
    row = isco_group_stats.loc[label]
    print(f"{label:<60} {int(row['n']):>5} {int(row['n_emigrants']):>9} "
          f"{row['emigration_rate']:>6.1%}")

# Emigration rates
isco_rate_lookup = isco_group_stats["emigration_rate"].to_dict()
df["isco_group_emigration_rate"] = df["isco_group_wave10"].map(isco_rate_lookup)

###############################################################################
# INDUSTRY-ONLY CLASSIFICATION
#
# A third grouping variable based solely on industry_q60_wave10.
# Groups the ~30 industry categories into 5-7 groups that best discriminate
# emigration outcomes. Uses rate-based clustering: sort industries by
# emigration rate, then group adjacent industries ensuring min 100 per group.
#
# NB: the description above is out of date. The code below does NOT cluster
# by rate. It keeps a hand-picked list of seven industries (KEEP_INDUSTRIES)
# as separate categories and puts every other industry into "Other"
# (missing -> "No industry data"). The emigration-rate table printed first
# is for information only. variable_recoding_5.R later folds
# "Media/marketing/PR" into "Other" because it is small.
###############################################################################

print("\n\n" + "=" * 70)
print("INDUSTRY-ONLY CLASSIFICATION")
print("=" * 70)

# Compute emigration rate per industry category
df_ind = df[mask_isco].copy()  # same analysis sample (non-null outcome + weight)
df_ind["industry_clean"] = df_ind["industry_q60_wave10"].fillna("missing")

ind_stats = df_ind.groupby("industry_clean").agg(
    n=("emigrant_2022_or_2023", "count"),
    n_emigrants=("emigrant_2022_or_2023", "sum"),
    emigration_rate=("emigrant_2022_or_2023", "mean")
).sort_values("emigration_rate", ascending=False)

print("\nIndustry emigration rates:")
print(ind_stats.to_string())

# ── Curated industry grouping ────────────────────────────────────────────────
# Select individual industries that are:
#   - Large and conceptually important, OR
#   - Have notably high or low emigration rates
# Everything else → "Other"

# Industries to keep as separate categories (Russian name → English label)
KEEP_INDUSTRIES = {
    # HIGH emigration rate
    "информационные технологии": "IT",
    "образование": "Education",
    "СМИ, маркетинг, реклама, пиар": "Media/marketing/PR",
    # LARGE and conceptually important
    "здравоохранение, фармацевтика": "Healthcare",
    "торговля, бытовые услуги": "Trade/retail",
    "строительство, архитектура, недвижимость": "Construction",
    # LOW emigration rate (conceptually important)
    "армия, МВД, органы безопасности": "Military/security",
}

# Build assignment map
ind_group_assignments = {}
for ru_name, en_label in KEEP_INDUSTRIES.items():
    ind_group_assignments[ru_name] = en_label

# Everything else → "Other", missing → "No industry data"
for ind_name in ind_stats.index:
    if ind_name == "missing":
        ind_group_assignments[ind_name] = "No industry data"
    elif ind_name not in ind_group_assignments:
        ind_group_assignments[ind_name] = "Other"

# Assign to dataset
df["industry_group_wave10"] = df["industry_q60_wave10"].fillna("missing").map(
    ind_group_assignments
)
df_ind["industry_group_wave10"] = df.loc[mask_isco, "industry_group_wave10"].values

# Compute stats
ind_group_stats = df_ind.groupby("industry_group_wave10").agg(
    n=("emigrant_2022_or_2023", "count"),
    n_emigrants=("emigrant_2022_or_2023", "sum"),
    emigration_rate=("emigrant_2022_or_2023", "mean")
).sort_values("emigration_rate", ascending=False)

# Print results
print("\n" + "=" * 60)
print("INDUSTRY GROUPS (ordered by emigration rate)")
print("=" * 60)
print(f"{'Group':<55} {'N':>5} {'Emigrants':>9} {'Rate':>7}")
print("-" * 78)

for label in ind_group_stats.index:
    row = ind_group_stats.loc[label]
    print(f"{label:<55} {int(row['n']):>5} {int(row['n_emigrants']):>9} "
          f"{row['emigration_rate']:>6.1%}")

# Emigration rates
ind_rate_lookup = ind_group_stats["emigration_rate"].to_dict()
df["industry_group_emigration_rate"] = df["industry_group_wave10"].map(ind_rate_lookup)

###############################################################################
# SECTOR CLASSIFICATION (private / state / self-employed)
#
# Classifies respondents by sector of employment using company_type_q76_wave10
# and employment_status2_wave10. Categories:
#   - Private sector (частная негосударственная организация)
#   - State sector (бюджетное учреждение, гос. корпорация, унитарное предприятие,
#                   орган гос. власти, орган местного самоуправления)
#   - Security forces (силовая структура — МВД, ФСБ, etc.)
#   - Self-employed (фрилансер/самозанятый or ИП from employment_status2)
#   - Other/unknown
#   - No sector data
#
# As implemented, there are only four outcomes (check classify_sector()):
#   "Self-employed/freelance" - if employment_status2 mentions working for
#        oneself, freelancing, self-employment or entrepreneurship (checked
#        FIRST, so it overrides the employer type);
#   "Private sector"          - private non-state organisation;
#   "State sector"            - budget institution, state corporation,
#        unitary enterprise, government or local-government body, AND the
#        security forces (силовая структура); there is no separate
#        security-forces category;
#   "No sector data"          - missing, plus non-profit organisations,
#        "hard to say" and "other".
###############################################################################

print("\n\n" + "=" * 70)
print("SECTOR CLASSIFICATION (private / state / self-employed)")
print("=" * 70)

def classify_sector(row):
    """Classify sector from company_type and employment_status2."""
    comp = row["company_type_q76_wave10"]
    emp2 = row["employment_status2_wave10"]

    # Check employment_status2 first for self-employed
    if pd.notna(emp2):
        emp2_lower = str(emp2).lower()
        if "на себя" in emp2_lower or "фрилансер" in emp2_lower or "самозанят" in emp2_lower:
            return "Self-employed/freelance"
        if "предприниматель" in emp2_lower:
            return "Self-employed/freelance"

    if pd.isna(comp) or str(comp).lower() == "missing":
        # No company type data — already handled self-employed above
        return "No sector data"

    comp_lower = str(comp).lower()

    if "частная" in comp_lower:
        return "Private sector"
    if any(x in comp_lower for x in ["силовая", "бюджетн", "государственная корпорац",
                                      "унитарн", "орган государствен",
                                      "орган местн"]):
        return "State sector"
    # "некоммерческая", "затрудняюсь ответить", "другое"
    return "No sector data"


# df.apply(f, axis=1) runs f once per ROW (axis=1), passing the row; the
# results form the new column - like pmap() / rowwise() + mutate() in R.
# Note: a missing employer type arrives here as NA (pd.isna() catches it);
# the extra check for the text "missing" is kept from an earlier version of
# the script, which replaced NA by that text, and is harmless.
df["sector_wave10"] = df.apply(classify_sector, axis=1)
df_sector = df[mask_isco].copy()
df_sector["sector_wave10"] = df.loc[mask_isco, "sector_wave10"].values

# Compute stats
sector_stats = df_sector.groupby("sector_wave10").agg(
    n=("emigrant_2022_or_2023", "count"),
    n_emigrants=("emigrant_2022_or_2023", "sum"),
    emigration_rate=("emigrant_2022_or_2023", "mean")
).sort_values("emigration_rate", ascending=False)

print("\n" + "=" * 60)
print("SECTOR GROUPS (ordered by emigration rate)")
print("=" * 60)
print(f"{'Sector':<30} {'N':>5} {'Emigrants':>9} {'Rate':>7}")
print("-" * 53)

for label in sector_stats.index:
    row = sector_stats.loc[label]
    print(f"{label:<30} {int(row['n']):>5} {int(row['n_emigrants']):>9} "
          f"{row['emigration_rate']:>6.1%}")

sector_rate_lookup = sector_stats["emigration_rate"].to_dict()
df["sector_emigration_rate"] = df["sector_wave10"].map(sector_rate_lookup)

# ── Save combined output ─────────────────────────────────────────────────────
# All three classifications in one mapping file
# One row per respondent (all rows of the input, not just the analysis
# sample), keyed by idstud, so variable_recoding_5.R can left_join it.
# (The file keeps its old name, employment_group_wave10_mapping.csv, although
# the tree-based variable of that name is no longer in it.)

output_cols = ["idstud",
               "isco_group_wave10", "isco_group_emigration_rate",
               "industry_group_wave10", "industry_group_emigration_rate",
               "sector_wave10", "sector_emigration_rate"]
df[output_cols].to_csv("data_cleaned/employment_group_wave10_mapping.csv",
                       index=False)

print(f"\nSaved: data_cleaned/employment_group_wave10_mapping.csv")
print(f"  {len(df)} rows")
print(f"  isco_group_wave10: {df['isco_group_wave10'].nunique()} groups")
print(f"  industry_group_wave10: {df['industry_group_wave10'].nunique()} groups")
print(f"  sector_wave10: {df['sector_wave10'].nunique()} groups")
print(f"\nSector distribution (full dataset):")
print(df["sector_wave10"].value_counts().to_string())

# ── Save the group tables for the ML report ─────────────────────────────────
# why: the ML report documents how these descriptive groupings were formed,
# so the size and emigration rate of every group are also written to
# results/. Nothing here changes the groupings themselves.
#   results/employment_groups_wave10.csv one row per group of each of the
#                                        three classifications: classification,
#                                        group, n, n_emigrants, emigration_rate
#                                        (unweighted, analysis sample)
os.makedirs("results", exist_ok=True)


def stats_block(stats, classification):
    """Group table (index = group) -> tidy rows with a 'classification' column."""
    out = stats.reset_index()
    out = out.rename(columns={out.columns[0]: "group"})
    out.insert(0, "classification", classification)
    return out[["classification", "group", "n", "n_emigrants", "emigration_rate"]]


group_tables = pd.concat([
    stats_block(isco_group_stats, "isco_group_wave10"),
    stats_block(ind_group_stats, "industry_group_wave10"),
    stats_block(sector_stats, "sector_wave10"),
], ignore_index=True)
group_tables.to_csv("results/employment_groups_wave10.csv", index=False)
print("Saved: results/employment_groups_wave10.csv")

# ── Record the software versions used ───────────────────────────────────────
# why: the paper reports the versions of the software behind every result;
# writing them here, at run time, keeps that statement true to the run.
with open("results/session_info_script5b.txt", "w", encoding="utf-8") as f:
    f.write(f"employment_grouping_5b.py\n")
    f.write(f"Python {platform.python_version()}\n")
    f.write(f"pandas {pd.__version__}\n")
    f.write(f"numpy {np.__version__}\n")
print("Saved: results/session_info_script5b.txt")

# ── Staleness guard ──────────────────────────────────────────────────────────
# The pipeline requires variable_recoding_5.R to be re-run after 5b.py so the
# new employment groupings are merged into df_migration_recoded.csv. If we
# don't warn, a user can silently use stale recoded data downstream.
# os.path.getmtime() returns a file's last-modified time; if the recoded data
# is older than the mapping just written, it cannot contain the new groups.
# (Right after this script runs this is always the case, so the warning is
# expected as a reminder to do the second pass of script 5.)
mapping_path = "data_cleaned/employment_group_wave10_mapping.csv"
recoded_path = "data_cleaned/df_migration_recoded.csv"
if os.path.exists(recoded_path):
    recoded_mtime = os.path.getmtime(recoded_path)
    mapping_mtime = os.path.getmtime(mapping_path)
    if recoded_mtime < mapping_mtime:
        print("\n" + "!" * 70)
        print("WARNING: df_migration_recoded.csv is OLDER than the new mapping file.")
        print("It does not yet include the employment grouping variables produced")
        print("by this run. Re-run variable_recoding_5.R before any downstream")
        print("analysis (reports, graphs, descriptive notebooks).")
        print("  Rscript variable_recoding_5.R")
        print("!" * 70)
