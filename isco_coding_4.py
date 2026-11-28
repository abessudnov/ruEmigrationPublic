###############################################################################
# isco_coding_4.py
#
# Step 4 in the data pipeline. Assigns ISCO-08 (International Standard
# Classification of Occupations) 4-digit codes to TrEC respondents using
# the Claude API (Sonnet 4.6). Reads Russian-language open-text occupation
# fields from df_migration_joined.csv and sends them in batches to Claude,
# which returns structured JSON with ISCO-08 codes and English titles.
#
# Supports waves 10, 11, and 12. Pass the wave number as a command-line arg:
#
#   python3 isco_coding_4.py 10
#   python3 isco_coding_4.py 11
#   python3 isco_coding_4.py 12
#
# Wave-specific field mapping:
#
#   Wave 11 (2022): 3 fields — occupation (Q41), job position (Q42),
#     job description (Q44). All respondents asked the same questions.
#
#   Wave 10 (2021): 5 fields — occupation (Q54), job position (Q57),
#     job description, industry (Q60, categorical), and a composite fallback
#     field (Q54/62/95, used only when Q54 is empty; "0" = missing).
#
#   Wave 12 (2023): 3 routing paths based on employment status (Q18):
#     Path A (employed / on leave): occupation (Q24), job position (Q25),
#       industry (Q29, categorical), occupation type (Q20, categorical).
#     Path B (not working): previous job occupation (Q73), previous job
#       occupation type (Q71, categorical).
#     Path C (maternity leave): pre-maternity occupation (Q83), pre-maternity
#       occupation type (Q81, categorical).
#     The build_parts() function routes each respondent to the correct path.
#
# Processing:
#   - Reads df_migration_joined.csv, selects wave-specific columns
#   - Strips whitespace and filters to rows with at least one non-empty field
#   - Sends occupation descriptions to Claude in batches of 30
#   - Claude returns JSON: [{"idx": N, "code": "XXXX", "title": "..."}]
#   - Saves progress after each batch (allows resuming interrupted runs)
#   - Will not re-run if the output file already exists (delete to re-run)
#
# Output:
#   data_cleaned/isco_codes_wave10.csv
#   data_cleaned/isco_codes_wave11.csv
#   data_cleaned/isco_codes_wave12.csv
#
# Each output CSV contains: idstud, source text columns, isco08_code,
# isco08_title. Code "0000" = unclassifiable (nonsense/irrelevant text).
#
# Requirements:
#   pip install anthropic pandas python-dotenv
#   ANTHROPIC_API_KEY in .env
###############################################################################
#
# =============================================================================
# GUIDE FOR READERS (written for R users who do not use Python much)
# =============================================================================
# What is ISCO-08? The International Standard Classification of Occupations
# (2008 version, maintained by the ILO) is the standard way of turning
# "what do you do for a living?" into a code. Codes are hierarchical:
#   2       = Professionals (1-digit "major group")
#   23      = Teaching professionals
#   234     = Primary school and early childhood teachers
#   2341    = Primary school teachers (4-digit "unit group")
# Codes allow occupations to be grouped (e.g. managers and professionals =
# major groups 1-2) and compared with other surveys.
#
# The problem: TrEC asks occupation as free text in Russian, often in several
# boxes (occupation, job title, what you do, industry). Coding several
# thousand answers by hand is slow; this script asks a large language model
# (Claude) to do the coding, following written rules (SYSTEM_PROMPT below),
# the way a trained human coder would follow a coding manual.
#
# Overall flow:
#   1. Read the wave number from the command line (10, 11 or 12).
#   2. Depending on the wave, define which columns hold the occupation text
#      and how to combine them into one description per person.
#   3. Stop if the output file already exists (no duplicate cost; coding is
#      fixed once done).
#   4. Read the data, clean the text, keep people with any occupation text.
#   5. Send 30 people at a time to Claude; get back a code and an English
#      title for each.
#   6. After every batch, write everything coded so far to the output CSV.
#
# Unlike script 3a (which codes distinct STRINGS), this script codes PEOPLE:
# one line per respondent, because the combination of several fields
# (occupation + position + description + industry) is what identifies the
# job. Results are stored by idstud.
#
# Python notes for R users:
#   sys.argv          the words typed after "python3" on the command line;
#                     sys.argv[1] is the first argument (e.g. "10").
#   if / elif / else  like if / else if / else in R.
#   row["col"]        the value of column "col" in one row (a dictionary).
#   "if x:"           with a string x is TRUE when x is not empty, so
#                     "if row['occupation']:" means "if an occupation was given".
#   " | ".join(parts) pastes the list elements together with " | " between
#                     them, like paste(parts, collapse = " | ").
#   zip(a, b)         walks through two lists side by side, pairing the
#                     first elements, then the second, and so on.
#   Counting starts at 0; x[1:] means "everything except the first element".
# =============================================================================

# ── Libraries ────────────────────────────────────────────────────────────────
import io        # treat a string as a file (used when reading the CSV)
import json      # parse the JSON answers returned by Claude
import os        # check whether the output file already exists
import sys       # read command-line arguments; exit with an error code
import time      # pause between API requests
import pandas as pd  # data frames
import anthropic     # Anthropic's library for calling Claude
from dotenv import load_dotenv  # load the API key from a .env file

# Load API key from .env file (expects ANTHROPIC_API_KEY)
load_dotenv()

# ── Parse wave argument ────────────────────────────────────────────────────
# The script must be told which wave to code. If no valid wave was given,
# print the correct usage and stop with exit code 1 (= "error"), rather than
# guessing. int() turns the text "10" into the number 10.

if len(sys.argv) < 2 or sys.argv[1] not in ("10", "11", "12"):
    print("Usage: python3 isco_coding_4.py <wave>")
    print("  wave: 10, 11, or 12")
    sys.exit(1)

WAVE = int(sys.argv[1])
print(f"=== ISCO-08 coding for wave {WAVE} ===")

# ── Wave-specific column configuration ─────────────────────────────────────
# Each wave block defines five things:
#   cols_needed  — columns to read from df_migration_joined.csv (including idstud)
#   occ_cols     — subset of cols_needed used to determine whether a row has
#                  any occupation data worth coding (at least one must be non-empty)
#   text_cols    — columns to clean (strip whitespace, convert NA to "")
#   build_parts  — function(row) → list of "label: value" strings for the prompt.
#                  These are joined with " | " and sent to Claude as one line per
#                  respondent. Only non-empty fields are included.
#   save_cols    — columns to include in the output CSV alongside idstud,
#                  isco08_code, and isco08_title (for provenance/audit)
#
# Defining build_parts() separately for each wave means the rest of the
# script (batching, calling the API, saving) is identical for all waves:
# only "what text describes this person's job" differs.
# Example of what build_parts() produces for one wave-11 respondent:
#   ["occupation: бухгалтер", "position: главный бухгалтер"]
# which is later sent as "17. occupation: бухгалтер | position: главный бухгалтер".
# Empty fields are left out so the model is not shown blank labels.

if WAVE == 11:
    OUTPUT_FILE = "data_cleaned/isco_codes_wave11.csv"

    # Wave 11 has three open-text employment fields asked to all working respondents.
    # No routing logic needed — all respondents get the same fields.
    cols_needed = [
        "idstud",
        "occupation_q41_wave11",
        "job_position_q42_wave11",
        "job_description_q44_wave11",
    ]
    # Columns that must have at least one non-empty value to keep the row
    occ_cols = [
        "occupation_q41_wave11",
        "job_position_q42_wave11",
        "job_description_q44_wave11",
    ]
    # All text columns to clean (strip whitespace)
    text_cols = occ_cols

    def build_parts(row):
        """Build prompt parts for a single wave 11 row."""
        parts = []
        if row["occupation_q41_wave11"]:
            parts.append(f"occupation: {row['occupation_q41_wave11']}")
        if row["job_position_q42_wave11"]:
            parts.append(f"position: {row['job_position_q42_wave11']}")
        if row["job_description_q44_wave11"]:
            parts.append(f"description: {row['job_description_q44_wave11']}")
        return parts

    # Columns to save in output CSV (in addition to idstud and isco fields)
    save_cols = [
        "occupation_q41_wave11",
        "job_position_q42_wave11",
        "job_description_q44_wave11",
    ]

elif WAVE == 10:
    OUTPUT_FILE = "data_cleaned/isco_codes_wave10.csv"

    # Wave 10 has four main occupation fields plus a composite fallback field.
    # The fallback (occupation_q_54_62_95) is a merged variable created by the
    # survey team from three different questions; it uses "0" as a placeholder
    # for missing values, which must be handled specially.
    cols_needed = [
        "idstud",
        "occupation_new_q54_wave10",
        "job_position_new_q57_wave10",
        "industry_q60_wave10",
        "job_description_wave10",
        "occupation_q_54_62_95_wave10",
    ]
    # A row is codeable if any of these five fields is non-empty
    occ_cols = [
        "occupation_new_q54_wave10",
        "job_position_new_q57_wave10",
        "industry_q60_wave10",
        "job_description_wave10",
        "occupation_q_54_62_95_wave10",
    ]
    text_cols = occ_cols

    def build_parts(row):
        """Build prompt parts for a single wave 10 row.

        Uses occupation_q_54_62_95_wave10 as a fallback only when
        occupation_new_q54_wave10 is missing or empty.
        """
        parts = []
        # Primary occupation field; fall back to composite variable
        occ = row["occupation_new_q54_wave10"]
        if not occ:
            fallback = row["occupation_q_54_62_95_wave10"]
            # The composite variable uses "0" as a placeholder for missing
            if fallback and fallback != "0":
                occ = fallback
        if occ:
            parts.append(f"occupation: {occ}")
        if row["job_position_new_q57_wave10"]:
            parts.append(f"position: {row['job_position_new_q57_wave10']}")
        if row["job_description_wave10"]:
            parts.append(f"description: {row['job_description_wave10']}")
        if row["industry_q60_wave10"]:
            parts.append(f"industry: {row['industry_q60_wave10']}")
        return parts

    save_cols = [
        "occupation_new_q54_wave10",
        "job_position_new_q57_wave10",
        "industry_q60_wave10",
        "job_description_wave10",
        "occupation_q_54_62_95_wave10",
    ]

elif WAVE == 12:

    # Wave 12 has three occupation paths depending on employment status (Q18):
    #   Path A (employed / on leave): current job — Q24, Q25, Q29, Q20
    #   Path B (not working):         previous job — Q73, Q71
    #   Path C (maternity leave):     pre-maternity job — Q83, Q81

    cols_needed = [
        "idstud",
        "employment_status_q18_wave12",
        # Path A — current job
        "occupation_open_q24_wave12",
        "job_position_open_q25_wave12",
        "industry_q29_wave12",
        "occupation_type_q20_wave12",
        # Path B — previous job
        "prev_occupation_open_q73_wave12",
        "prev_occupation_type_q71_wave12",
        # Path C — pre-maternity job
        "premat_occupation_open_q83_wave12",
        "premat_occupation_type_q81_wave12",
    ]

    # Filter: keep rows where ANY occupation open-text field is non-empty.
    # Only open-text fields are included here (not categorical occupation_type
    # fields), because a categorical type alone (e.g. "specialist") is too
    # vague for meaningful ISCO coding without an accompanying text description.
    occ_cols = [
        "occupation_open_q24_wave12",
        "job_position_open_q25_wave12",
        "prev_occupation_open_q73_wave12",
        "premat_occupation_open_q83_wave12",
    ]

    # All non-ID columns need whitespace cleaning (the SPSS source data uses
    # long whitespace strings as placeholders for empty values)
    text_cols = cols_needed[1:]  # all except idstud

    def build_parts(row):
        """Build prompt parts for a single wave 12 row.

        Routes to different field sets based on employment status (Q18):
        - Path A (employed / on paid or unpaid leave): q24, q25, q29, q20
        - Path B (not working): q73, q71
        - Path C (maternity / childcare leave): q83, q81
        """
        parts = []
        status = row["employment_status_q18_wave12"]

        # why routing: in wave 12 the questionnaire asked different
        # occupation questions depending on Q18. A person who is not working
        # was asked about their PREVIOUS job; a person on maternity leave
        # about the job BEFORE the leave. Using the right set of questions
        # for each person gives everyone their most recent occupation.
        # "не работаю" = "I do not work".
        if status == "не работаю":
            # Path B: previous job
            if row["prev_occupation_open_q73_wave12"]:
                parts.append(
                    f"occupation: {row['prev_occupation_open_q73_wave12']}"
                )
            if row["prev_occupation_type_q71_wave12"]:
                parts.append(
                    f"occupation type: {row['prev_occupation_type_q71_wave12']}"
                )
        # (The wave-12 label is "нахожусь в декретном отпуске или в отпуске
        # по уходу за ребёнком", spelled with ё, so in practice it is the
        # "декретн" test that matches it.)
        elif "декретн" in status or "уход за ребенком" in status:
            # Path C: pre-maternity job
            # Match "декретный отпуск" and "отпуск по уходу за ребенком" variants.
            # Use "уход за ребенком" (not just "уход") to avoid matching unrelated
            # statuses that contain "уход" (e.g. "уход с работы").
            if row["premat_occupation_open_q83_wave12"]:
                parts.append(
                    f"occupation: {row['premat_occupation_open_q83_wave12']}"
                )
            if row["premat_occupation_type_q81_wave12"]:
                parts.append(
                    f"occupation type: {row['premat_occupation_type_q81_wave12']}"
                )
        else:
            # Path A: current job (работаю, on leave, or any other status)
            if row["occupation_open_q24_wave12"]:
                parts.append(
                    f"occupation: {row['occupation_open_q24_wave12']}"
                )
            if row["job_position_open_q25_wave12"]:
                parts.append(
                    f"position: {row['job_position_open_q25_wave12']}"
                )
            if row["industry_q29_wave12"]:
                parts.append(
                    f"industry: {row['industry_q29_wave12']}"
                )
            if row["occupation_type_q20_wave12"]:
                parts.append(
                    f"occupation type: {row['occupation_type_q20_wave12']}"
                )

        return parts

    save_cols = [
        "employment_status_q18_wave12",
        "occupation_open_q24_wave12",
        "job_position_open_q25_wave12",
        "industry_q29_wave12",
        "occupation_type_q20_wave12",
        "prev_occupation_open_q73_wave12",
        "prev_occupation_type_q71_wave12",
        "premat_occupation_open_q83_wave12",
        "premat_occupation_type_q81_wave12",
    ]

    OUTPUT_FILE = "data_cleaned/isco_codes_wave12.csv"

# ── Configuration ───────────────────────────────────────────────────────────

# why 30 (smaller than the 200 in script 3a): each person's description is
# several fields long and each answer needs a code and a title, so a batch
# of 30 keeps the request and the reply short, quick, and within the
# 20-second timeout below.
BATCH_SIZE = 30          # Rows per API call — balances context usage vs overhead
MODEL = "claude-sonnet-4-6"
MAX_RETRIES = 3          # Retries per batch on API/parse errors
RETRY_DELAY = 5          # Base delay between retries (seconds)
REQUEST_TIMEOUT = 20     # Per-request timeout — skip batch if exceeded
REQUESTS_PER_MINUTE = 50 # Stay within Anthropic rate limits
REQUEST_INTERVAL = 60.0 / REQUESTS_PER_MINUTE  # 1.2s delay between batches

# ── Check if output already exists ─────────────────────────────────────────
# Safety guard: refuse to re-run if output exists. This prevents accidental
# duplicate API costs. Delete the output file manually to force a re-run.

if os.path.exists(OUTPUT_FILE):
    print(f"Output already exists: {OUTPUT_FILE}")
    print("To re-run the API coding, delete this file first.")
    exit(0)

# ── Read data ───────────────────────────────────────────────────────────────
# Read df_migration_joined.csv (produced by data_merging_2.R), selecting only
# the wave-specific columns defined above. Binary read + decode handles
# occasional broken UTF-8 bytes in Russian text from SPSS conversion.

with open("data_cleaned/df_migration_joined.csv", "rb") as f:
    content = f.read().decode("utf-8", errors="replace")

# usecols= reads only the columns listed for this wave (like
# read_csv(col_select = ...) in R), which is faster for this wide file.
df = pd.read_csv(io.StringIO(content), usecols=cols_needed, low_memory=False)
print(f"Input: {df.shape[0]} rows")

# ── Filter to rows with at least one non-empty occupation field ─────────────
# Clean all text columns: fill NaN with "", convert to string, strip whitespace.
# This normalises SPSS-origin whitespace placeholders to empty strings.

# After this, "no answer" is always the empty string "" (never NaN or a run
# of spaces), so the simple "if row[...]:" tests in build_parts() work.
for col in text_cols:
    df[col] = df[col].fillna("").astype(str).str.strip()

# For wave 10, the composite variable uses "0" as missing — treat it as empty
# for the purpose of row filtering
if WAVE == 10:
    filter_df = df[occ_cols].copy()
    filter_df["occupation_q_54_62_95_wave10"] = filter_df[
        "occupation_q_54_62_95_wave10"
    ].replace("0", "")
    mask = filter_df.replace("", pd.NA).notna().any(axis=1)
else:
    mask = df[occ_cols].replace("", pd.NA).notna().any(axis=1)

# How the "mask" lines work: .replace("", pd.NA) turns empty strings back
# into missing values; .notna() marks non-missing cells TRUE; .any(axis=1)
# asks, row by row, "is at least one of these columns non-missing?". The
# result is a TRUE/FALSE vector, one per person, used to filter rows
# (like filter(if_any(occ_cols, ~ .x != "")) in dplyr).
# reset_index(drop=True) renumbers the kept rows 0, 1, 2, ... so that row
# positions can be used as the index numbers sent to the model.
df_work = df[mask].reset_index(drop=True)
print(f"Rows with occupation data: {len(df_work)}")

# Track completed codings by idstud → {isco08_code, isco08_title}
# (A dictionary keyed by respondent ID. df_todo holds the same rows as
# df_work: every person with occupation text is coded.)
completed = {}
df_todo = df_work.reset_index(drop=True)
total_todo = len(df_todo)
print(f"Rows to code: {total_todo}")

# ── Claude API prompt ───────────────────────────────────────────────────────
# The coding manual given to the model with every batch. Points to note:
#   * if a 4-digit code cannot be justified, a less detailed 3- or 2-digit
#     code is allowed, so vague answers are coded at the level the
#     information supports rather than forced into a guess;
#   * "0000" / "UNCLASSIFIABLE" is the code for nonsense or empty content;
#   * armed forces have their own ISCO major group 0;
#   * students with part-time jobs are coded by the job.
# Answers come back as JSON with the respondent's line number ("idx"), so
# each code can be attached to the right person.

SYSTEM_PROMPT = """You are an expert in occupation classification using the ISCO-08 (International Standard Classification of Occupations) system. You will receive a batch of Russian-language job descriptions from survey respondents, each with up to several fields:
- occupation: the respondent's stated occupation/profession
- position: their specific job title or position
- description: a brief description of their daily work tasks
- industry: the industry/sector they work in (if available)
- occupation type: the broad occupational category (e.g. manager, specialist, skilled worker)

Your task: Assign the most specific ISCO-08 4-digit code for each entry.

RULES:
- Return a 4-digit ISCO-08 code (e.g. 2341 for primary school teacher)
- If the information is too vague for a 4-digit code, use the most specific level possible (3-digit or 2-digit)
- If the fields contain nonsense, irrelevant text, or are completely unclassifiable, return code "0000" with title "UNCLASSIFIABLE"
- For military personnel, use ISCO group 0 codes (e.g. 0110, 0210, 0310)
- For students reporting part-time jobs, classify the job itself, not the student status
- Use the English ISCO-08 title for the occupation

OUTPUT FORMAT:
Return a JSON array where each element is:
{"idx": <index number>, "code": "<ISCO-08 code>", "title": "<English ISCO-08 occupation title>"}

Return ONLY the JSON array, no other text."""

# ── API call function ───────────────────────────────────────────────────────

client = anthropic.Anthropic()


def call_claude_batch(rows_batch, batch_indices):
    """Send a batch of occupation descriptions to Claude for ISCO-08 coding.

    Each row is converted to a numbered line like:
      0. occupation: бухгалтер | position: главный бухгалтер | industry: торговля

    Claude returns a JSON array with one object per line:
      [{"idx": 0, "code": "1211", "title": "Finance manager"}, ...]

    Handles retries on JSON parse errors and rate limits. On timeout, returns
    None to signal the caller to skip the batch. After all retries exhausted,
    marks the entire batch as UNCLASSIFIABLE.
    """
    # Build the user message: one numbered line per respondent
    # The numbers are the respondents' positions in df_todo (0, 1, 2, ...,
    # continuing across batches), not their idstud, so no survey IDs are
    # sent to the API.
    lines = []
    for idx, row in zip(batch_indices, rows_batch):
        parts = build_parts(row)
        lines.append(f"{idx}. {' | '.join(parts)}")

    user_msg = (
        f"Classify the following {len(rows_batch)} occupations into ISCO-08 codes:\n\n"
        + "\n".join(lines)
    )

    # Up to three attempts. Each kind of failure is handled differently in
    # the "except" blocks below (try/except is Python's tryCatch()).
    for attempt in range(MAX_RETRIES):
        try:
            response = client.messages.create(
                model=MODEL,
                max_tokens=4096,
                system=SYSTEM_PROMPT,
                messages=[{"role": "user", "content": user_msg}],
                timeout=REQUEST_TIMEOUT,
            )
            text = response.content[0].text.strip()

            # Remove markdown code fences if present
            # (models sometimes wrap the JSON in ```json ... ``` markers;
            # drop the first line and anything from the last ``` onwards)
            if text.startswith("```"):
                text = text.split("\n", 1)[1]
                if text.endswith("```"):
                    text = text[: text.rfind("```")]
                text = text.strip()

            # Turn the JSON text into a list of dictionaries and return it.
            results = json.loads(text)
            return results

        except json.JSONDecodeError as e:
            # Reply was not valid JSON: wait 5 seconds and try again.
            print(f"\n  JSON parse error on attempt {attempt + 1}: {e}")
            if attempt < MAX_RETRIES - 1:
                time.sleep(RETRY_DELAY)
        except anthropic.APITimeoutError:
            print(f"\n  Timeout on attempt {attempt + 1}, skipping batch")
            return None  # Signal to skip this batch
        except anthropic.RateLimitError:
            # Too many requests: wait progressively longer (10s, 20s, 30s).
            wait = RETRY_DELAY * (attempt + 1) * 2
            print(f"\n  Rate limited, waiting {wait}s...")
            time.sleep(wait)
        except Exception as e:
            print(f"\n  API error on attempt {attempt + 1}: {e}")
            if attempt < MAX_RETRIES - 1:
                time.sleep(RETRY_DELAY)

    # All retries failed — return unclassifiable for this batch
    print(f"\n  WARNING: All retries failed, marking batch as UNCLASSIFIABLE")
    return [{"idx": idx, "code": "0000", "title": "UNCLASSIFIABLE"}
            for idx in batch_indices]


# ── Process in batches ──────────────────────────────────────────────────────

print(f"\nCoding {total_todo} occupations via Claude API...")
print(f"  Model: {MODEL}, batch size: {BATCH_SIZE}")
print(f"  Rate limit: {REQUESTS_PER_MINUTE} req/min ({REQUEST_INTERVAL:.1f}s between)")

# Number of batches, rounded up ("//" is integer division, like %/% in R).
n_batches = (total_todo + BATCH_SIZE - 1) // BATCH_SIZE
coded_count = 0
skipped_count = 0

for batch_num in range(n_batches):
    start = batch_num * BATCH_SIZE
    end = min(start + BATCH_SIZE, total_todo)
    # .iloc[start:end] selects rows by position (like df[start:end, ] in R,
    # but 0-based and excluding the end row).
    # to_dict("records") turns those rows into a list of dictionaries, one
    # per person, which is the form build_parts() expects.
    batch_df = df_todo.iloc[start:end]
    batch_rows = batch_df.to_dict("records")
    batch_indices = list(range(start, end))

    # Progress indicator
    # "\r" returns the cursor to the start of the line, so the progress line
    # is overwritten in place instead of printing hundreds of lines.
    pct = (coded_count / total_todo) * 100
    print(f"\r  Progress: {pct:5.1f}% ({coded_count}/{total_todo}) — "
          f"batch {batch_num + 1}/{n_batches}", end="", flush=True)

    results = call_claude_batch(batch_rows, batch_indices)

    if results is None:
        # Timeout — mark batch as skipped
        for i, (_, row) in zip(batch_indices, batch_df.iterrows()):
            completed[int(row["idstud"])] = {
                "isco08_code": "SKIPPED",
                "isco08_title": "SKIPPED_TIMEOUT",
            }
        skipped_count += len(batch_indices)
        coded_count += len(batch_indices)
    else:
        # Map results back to idstud
        # First build a dictionary line number -> answer. Then go through the
        # people in this batch: if the model returned an answer for their
        # line number, store it under their idstud; if it skipped someone,
        # record them as UNCLASSIFIABLE so nobody silently disappears.
        # (Codes are stored as text so that leading zeros, e.g. "0110" for
        # armed forces, are not lost.)
        idx_to_result = {item["idx"]: item for item in results}
        for i, (_, row) in zip(batch_indices, batch_df.iterrows()):
            if i in idx_to_result:
                completed[int(row["idstud"])] = {
                    "isco08_code": str(idx_to_result[i]["code"]),
                    "isco08_title": idx_to_result[i]["title"],
                }
            else:
                completed[int(row["idstud"])] = {
                    "isco08_code": "0000",
                    "isco08_title": "UNCLASSIFIABLE",
                }
        coded_count += len(batch_rows)

    # Save progress after each batch — write all completed rows to disk.
    # This means if the script is interrupted, completed batches are preserved
    # in the output file (though the script will refuse to re-run while the
    # file exists, so manual cleanup is needed before resuming).
    # Each saved row contains the ID, the original text fields (so any code
    # can be checked against what the respondent actually wrote) and the
    # assigned code and title. The whole file is rewritten every batch.
    _save_rows = []
    for _, row in df_work.iterrows():
        sid = int(row["idstud"])
        if sid in completed:
            out = {"idstud": sid}
            for c in save_cols:
                out[c] = row[c]
            out["isco08_code"] = completed[sid]["isco08_code"]
            out["isco08_title"] = completed[sid]["isco08_title"]
            _save_rows.append(out)
    pd.DataFrame(_save_rows).to_csv(OUTPUT_FILE, index=False)

    # Rate limit
    if batch_num < n_batches - 1:
        time.sleep(REQUEST_INTERVAL)

# Final progress
print(f"\r  Progress: 100.0% ({total_todo}/{total_todo}) — done!          ")

# ── Summary ─────────────────────────────────────────────────────────────────

total_coded = len(completed)
n_classified = sum(1 for v in completed.values()
                   if v["isco08_code"] not in ("0000", "SKIPPED"))
n_unclass = sum(1 for v in completed.values() if v["isco08_code"] == "0000")
n_skipped = sum(1 for v in completed.values() if v["isco08_code"] == "SKIPPED")

print(f"\nResults:")
print(f"  Total coded: {total_coded}")
print(f"  Successfully classified: {n_classified}")
print(f"  Unclassifiable: {n_unclass}")
print(f"  Skipped (timeout): {n_skipped}")
print(f"\nSaved to: {OUTPUT_FILE}")
