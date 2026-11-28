###############################################################################
# university_recoding_3a.py
#
# Uses Claude API to normalise raw university name strings from the TrEC panel
# (waves 5–10) into official university names or standard abbreviations.
#
# Claude does NOT see the Interfax list — it just resolves informal names,
# typos, abbreviations, and truncated text into the most likely official
# university name. Non-university strings (colleges, technikums) are flagged.
#
# Run after data_merging_2.R and before university_matching_3b.py.
# Output: data_cleaned/university_names_recoded.csv
#   Columns: uni_name, recoded_name
#
# This script only calls the API if the output file does not already exist.
# To force a re-run, delete data_cleaned/university_names_recoded.csv.
#
# Requirements:
#   pip install anthropic pandas python-dotenv
#   ANTHROPIC_API_KEY in .env
#
# Usage (from the project root):
#   python3 university_recoding_3a.py
###############################################################################
#
# =============================================================================
# GUIDE FOR READERS (written for R users who do not use Python much)
# =============================================================================
# The problem. In waves 5-10 respondents typed the name of their university
# into an open text box. The same university appears in dozens of forms:
# "МГУ", "мгу им. Ломоносова", "Московский государственный университет",
# "Вышка" (slang for the Higher School of Economics), misspellings, branch
# campuses, and so on. To create a variable such as "attended a top-100
# university" we first need one standard name per university.
#
# The approach. Doing this by hand for a few thousand distinct strings would
# take days, and simple fuzzy text matching makes many mistakes with Russian
# abbreviations and slang. Instead the script sends the strings to a large
# language model (Claude, via Anthropic's API) with written instructions,
# and asks it to return the official name of each university. The model
# acts like a well-informed research assistant doing the coding.
#
# What happens, in order:
#   1. Stop immediately if the output file already exists (so re-running the
#      pipeline does not pay for, or change, the coding a second time).
#   2. Read the merged data and collect every DISTINCT university string from
#      the eight university-name columns. Coding distinct strings (rather than
#      respondents) means each spelling is coded once.
#   3. Send the strings to Claude in batches of 200, with the instructions
#      in SYSTEM_PROMPT, and read back its answers.
#   4. Save a two-column lookup table: original string -> official name.
# The actual matching to the Interfax ranking happens in the next script
# (3b), which uses fixed, transparent rules; this script only standardises.
#
# A few Python basics used below, with R equivalents:
#   import x            ~ library(x)
#   x = 5               ~ x <- 5
#   [a, b, c]           a "list"  ~ c(a, b, c) or list(a, b, c)
#   {"a": 1, "b": 2}    a "dictionary": values looked up by key, like a
#                       named list (d["a"] is 1)
#   set()               a collection that keeps each value only once
#                       (like unique(), but maintained as you add)
#   for x in y:         loops; the indented block below is the loop body.
#                       Python uses indentation instead of { }.
#   f"text {x}"         an "f-string": inserts the value of x into the text,
#                       like glue("text {x}") or paste0("text ", x)
#   def f(a, b):        defines a function, like f <- function(a, b) { }
#   try: / except:      run some code and, if it fails with an error, run the
#                       "except" block instead (like tryCatch()).
#   Counting starts at 0 in Python: the first element of a list is x[0].
#   x[a:b] takes elements a, a+1, ..., b-1 (the end point is excluded).
# =============================================================================

# ── Libraries ────────────────────────────────────────────────────────────────
import io        # lets us treat a string of text as if it were a file
import json      # reads the JSON-formatted answers that Claude returns
import os        # file-system helpers (does a file exist?)
import time      # time.sleep() to pause between API calls
import pandas as pd  # data frames for Python (the dplyr/readr equivalent)
import anthropic     # Anthropic's official library for calling Claude
from dotenv import load_dotenv  # reads settings such as API keys from a .env file

# Load API key from .env file
# why: the key is a password-like secret; it is kept in a .env file (not in
# the code or in git) and load_dotenv() makes it available to this program as
# an environment variable, where the anthropic library looks for it.
load_dotenv()

# ── Configuration ───────────────────────────────────────────────────────────
# Settings collected in one place. Names in CAPITALS are a Python convention
# for "constants": values set once and not changed later.

OUTPUT_FILE = "data_cleaned/university_names_recoded.csv"
# why 200: large enough to need only a handful of calls, small enough that
# the model's reply (one line per string) fits comfortably within the
# max_tokens limit set below, and a failed batch loses only 200 strings.
BATCH_SIZE = 200  # Number of university strings per API call
MODEL = "claude-sonnet-4-6"
MAX_RETRIES = 3   # how many times to retry a batch that fails
RETRY_DELAY = 5  # seconds
# The API limits how many requests an account may send per minute. Pausing
# 60/50 = 1.2 seconds between calls keeps the script below that limit.
REQUESTS_PER_MINUTE = 50  # API tier rate limit
REQUEST_INTERVAL = 60.0 / REQUESTS_PER_MINUTE  # 1.2 seconds between requests

# ── Check if output already exists ─────────────────────────────────────────
# why: API coding costs money and an LLM may not give exactly the same answer
# twice. Once a lookup table exists, it is the fixed record of the coding;
# the rest of the pipeline depends on it. exit(0) ends the program
# normally ("0" means "no error").

if os.path.exists(OUTPUT_FILE):
    print(f"Output already exists: {OUTPUT_FILE}")
    print("To re-run the API recoding, delete this file first.")
    exit(0)

# ── Read data ───────────────────────────────────────────────────────────────

# Read with error handling for occasional broken UTF-8 bytes
# why: a few typed answers contain corrupted characters that would make a
# normal read fail. The file is read as raw bytes ("rb"), decoded to text with
# errors="replace" (bad bytes become a "?"-like symbol instead of an error),
# and the resulting text is handed to pandas through io.StringIO, which makes
# a string look like a file.
# "with open(...) as f:" opens the file and closes it automatically at the
# end of the indented block.
# low_memory=False asks pandas to read the whole file before deciding each
# column's type, avoiding mixed-type warnings for this wide file.
with open("data_cleaned/df_migration_joined.csv", "rb") as f:
    content = f.read().decode("utf-8", errors="replace")
df = pd.read_csv(io.StringIO(content), low_memory=False)
print(f"Input dimensions: {df.shape[0]} rows x {df.shape[1]} columns")

# ── Extract unique university strings ───────────────────────────────────────

# The eight columns (created in data_merging_2.R) that contain a typed
# university name: current university in waves 5-10, plus the "which
# university did you graduate from" question in waves 5 and 6.
uni_cols = [
    "university_name_wave5", "university_graduated_name_wave5",
    "university_name_wave6", "university_graduated_name_wave6",
    "university_name_wave7", "university_name_wave8",
    "university_name_wave9", "university_name_wave10",
]

# Collect all unique non-NA university strings
all_uni_strings = set()
# Answers that are not university names at all: empty, "NA", "question not
# asked", "another university", "another educational institution". They are
# removed so they are not sent to the model.
placeholders = {"", "NA", "Вопрос не задавался", "Другой вуз", "Другое учебное заведение"}

for col in uni_cols:
    # Skip (with a warning) any column that is missing from the data,
    # rather than crashing.
    if col not in df.columns:
        print(f"  Warning: column {col} not found, skipping")
        continue
    # Take the column, drop missing values (dropna), make sure everything is
    # text (astype(str)) and remove leading/trailing spaces (str.strip),
    # so " МГУ" and "МГУ" count as the same string.
    vals = df[col].dropna().astype(str).str.strip()
    # Keep only values NOT in the placeholder list ("~" means NOT, like "!" in R).
    vals = vals[~vals.isin(placeholders)]
    # Add them to the set; duplicates are ignored automatically.
    all_uni_strings.update(vals.tolist())

# Turn the set into an alphabetically sorted list. why: a set has no fixed
# order, but the batching and the index numbers used below need one.
all_uni_strings = sorted(all_uni_strings)
print(f"Unique university strings to normalise: {len(all_uni_strings)}")

# ── Claude API prompt ───────────────────────────────────────────────────────
# The "system prompt" is the standing instruction given to the model with
# every batch: its role, the kinds of strings to expect, the coding rules,
# and the exact output format. It plays the role of a coding manual given to
# a human coder. Two special codes are defined:
#   NOT_UNIVERSITY  - a college, technical or vocational school (these do not
#                     count as higher education in our variables);
#   UNIDENTIFIABLE  - too vague to code, or not a real university.
# The instruction "Do NOT invent universities" guards against the model
# producing a plausible-sounding but non-existent name.
# Answers come back as JSON - a standard text format for structured data -
# so the program can read them reliably. Each answer carries the index
# number ("idx") of the string it refers to, so answers can be matched back
# to the right string even if the model reorders or skips any.
# (Triple quotes """...""" allow a string to span several lines.)

SYSTEM_PROMPT = """You are an expert on Russian higher education institutions. You will receive a list of strings that respondents typed as their university name in a survey. These strings may be:
- Official full names (correct as-is)
- Well-known abbreviations (e.g. МГУ, ВШЭ, МФТИ, ИТМО)
- Informal or shortened names (e.g. "Вышка", "Бауманка", "Плешка")
- Names with typos, missing letters, or truncated text
- Names of branches/filials (e.g. "Казанский филиал ВШЭ")
- Names of colleges (колледж), technical schools (техникум), or non-university institutions

Your task: For each string, output the most likely OFFICIAL full name of the university, OR its standard abbreviation if the full name is not recoverable.

RULES:
- For branches/filials: return the PARENT university's official name (e.g. "Казанский филиал ВШЭ" → "Национальный исследовательский университет Высшая школа экономики")
- For colleges (колледж), technical schools (техникум, училище), vocational schools, and non-university institutions: return "NOT_UNIVERSITY"
- For strings that are too vague, meaningless, or unidentifiable (e.g. "Колледж", "Институт", single words): return "UNIDENTIFIABLE"
- If you can identify the university but are unsure of the exact official name, return your best guess at the official name
- Do NOT invent universities — if a name doesn't correspond to any real Russian university you know, return "UNIDENTIFIABLE"

OUTPUT FORMAT:
Return a JSON array where each element is an object with:
- "idx": the index number from the input
- "official_name": the official full name, standard abbreviation, "NOT_UNIVERSITY", or "UNIDENTIFIABLE"

Return ONLY the JSON array, no other text."""

# ── API call function ───────────────────────────────────────────────────────

# Create the connection object ("client") once; it finds the API key in the
# environment variable ANTHROPIC_API_KEY loaded from .env above.
client = anthropic.Anthropic()


def call_claude_batch(strings, batch_start_idx):
    """Send a batch of university strings to Claude for name normalisation.

    Returns a list of dictionaries [{"idx": int, "official_name": str}, ...].
    If every retry fails, returns UNIDENTIFIABLE for the whole batch, so a
    failure shows up as missing codes rather than stopping the script.
    """
    # Build the message text: one numbered line per string, e.g.
    #   "0. МГУ\n1. Вышка\n..."
    # enumerate(strings, start=k) yields (k, first), (k+1, second), ...;
    # numbering continues across batches (batch 2 starts at 200), so every
    # string has a unique index in the whole list. "\n".join(...) glues the
    # lines together with line breaks (like paste(..., collapse = "\n")).
    input_text = "\n".join(
        f"{i}. {s}" for i, s in enumerate(strings, start=batch_start_idx)
    )

    user_msg = (
        f"Normalise the following {len(strings)} university strings "
        f"(indices {batch_start_idx} to {batch_start_idx + len(strings) - 1}):\n\n"
        f"{input_text}"
    )

    # Try up to MAX_RETRIES times. range(3) gives 0, 1, 2.
    for attempt in range(MAX_RETRIES):
        try:
            # The actual request to the model: which model, the maximum
            # length of the reply (8192 "tokens", roughly word fragments),
            # the standing instructions, and the batch as the user message.
            response = client.messages.create(
                model=MODEL,
                max_tokens=8192,
                system=SYSTEM_PROMPT,
                messages=[{"role": "user", "content": user_msg}],
            )
            # Parse response
            # The reply text is in response.content[0].text.
            text = response.content[0].text.strip()
            # Remove markdown code fences if present
            # why: models sometimes wrap JSON in ```json ... ``` markers even
            # when told not to; these would make json.loads() fail. The code
            # drops the first line (the opening marker) and everything from
            # the last ``` onwards.
            if text.startswith("```"):
                text = text.split("\n", 1)[1]
                if text.endswith("```"):
                    text = text[: text.rfind("```")]
                text = text.strip()

            # Convert the JSON text into a Python list of dictionaries.
            results = json.loads(text)
            # "return" leaves the function (and the retry loop) on success.
            return results

        # Different kinds of failure are handled separately:
        except json.JSONDecodeError as e:
            # The reply was not valid JSON (e.g. cut off): wait and retry.
            print(f"  JSON parse error on attempt {attempt + 1}: {e}")
            if attempt < MAX_RETRIES - 1:
                time.sleep(RETRY_DELAY)
        except anthropic.RateLimitError:
            # Too many requests: wait longer each time (5s, 10s, 15s).
            wait = RETRY_DELAY * (attempt + 1)
            print(f"  Rate limited, waiting {wait}s...")
            time.sleep(wait)
        except Exception as e:
            # Any other error (network problem, server error): wait and retry.
            print(f"  API error on attempt {attempt + 1}: {e}")
            if attempt < MAX_RETRIES - 1:
                time.sleep(RETRY_DELAY)

    # If all retries failed, return unidentifiable for all
    # (This line is only reached if no attempt returned successfully.)
    print(f"  WARNING: All retries failed for batch starting at {batch_start_idx}")
    return [{"idx": batch_start_idx + i, "official_name": "UNIDENTIFIABLE"}
            for i in range(len(strings))]


# ── Process in batches ──────────────────────────────────────────────────────

print(f"\nNormalising {len(all_uni_strings)} strings via Claude API...")
print(f"  Model: {MODEL}, batch size: {BATCH_SIZE}")
print(f"  Rate limit: {REQUESTS_PER_MINUTE} req/min ({REQUEST_INTERVAL:.1f}s between requests)")

# Store results: index → official name returned by Claude
# (an empty dictionary that will be filled as {0: "name", 1: "name", ...})
normalised_names = {}

# Number of batches, rounded UP: "//" is integer division (like %/% in R),
# and adding BATCH_SIZE - 1 first turns rounding down into rounding up
# (e.g. 401 strings -> 3 batches, not 2).
n_batches = (len(all_uni_strings) + BATCH_SIZE - 1) // BATCH_SIZE

for batch_num in range(n_batches):
    # Positions of this batch in the full list: 0-199, 200-399, ...
    # min() makes sure the last batch does not run past the end of the list.
    start = batch_num * BATCH_SIZE
    end = min(start + BATCH_SIZE, len(all_uni_strings))
    batch = all_uni_strings[start:end]

    # end=" " keeps the cursor on the same line, so the result count printed
    # below appears next to the batch number.
    print(f"  Batch {batch_num + 1}/{n_batches} (strings {start}–{end - 1})...", end=" ")

    results = call_claude_batch(batch, start)

    # Store normalised names
    # Each item is one answer {"idx": ..., "official_name": ...}; store it in
    # the dictionary under its index, and count how many were real
    # universities (for the progress message only).
    n_uni = 0
    for item in results:
        idx = item["idx"]
        name = item["official_name"]
        normalised_names[idx] = name
        if name not in ("NOT_UNIVERSITY", "UNIDENTIFIABLE"):
            n_uni += 1

    print(f"{n_uni} universities identified")

    # Rate limit: wait to stay under 50 requests/minute
    # (no need to wait after the last batch)
    if batch_num < n_batches - 1:
        time.sleep(REQUEST_INTERVAL)

# ── Summary ─────────────────────────────────────────────────────────────────
# Counts of each kind of result, printed for a quick sanity check.
# "sum(1 for v in ... if ...)" counts the values meeting the condition,
# like sum(condition) in R.

n_universities = sum(
    1 for v in normalised_names.values()
    if v not in ("NOT_UNIVERSITY", "UNIDENTIFIABLE")
)
n_not_uni = sum(1 for v in normalised_names.values() if v == "NOT_UNIVERSITY")
n_unident = sum(1 for v in normalised_names.values() if v == "UNIDENTIFIABLE")
print(f"\nResults:")
print(f"  Universities identified: {n_universities}")
print(f"  Not a university: {n_not_uni}")
print(f"  Unidentifiable: {n_unident}")

# ── Save output ─────────────────────────────────────────────────────────────
# Build the lookup table: for each original string (in the same sorted order
# used for the index numbers), its recoded name. normalised_names.get(i, X)
# returns the stored answer for index i, or X if the model never returned
# an answer for that index - so a skipped string becomes UNIDENTIFIABLE
# rather than causing an error.

rows = []
for i, uni_name in enumerate(all_uni_strings):
    rows.append({
        "uni_name": uni_name,
        "recoded_name": normalised_names.get(i, "UNIDENTIFIABLE"),
    })

# Convert the list of rows into a data frame and write it as CSV.
# index=False stops pandas from adding a column of row numbers.
output_df = pd.DataFrame(rows)
output_df.to_csv(OUTPUT_FILE, index=False)

print(f"\nSaved to: {OUTPUT_FILE}")
print(f"Total rows: {len(output_df)}")
