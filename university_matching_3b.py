###############################################################################
# university_matching_3b.py
#
# Matches Claude-recoded university names against the Interfax top-100
# university ranking (2020).
#
# Reads the output of university_recoding_3a.py (which normalised raw survey
# strings via Claude API) and matches against Interfax using deterministic
# text normalisation + a manual alias map for known edge cases.
#
# NO fuzzy matching — avoids false positives from structurally similar names.
#
# Run after university_recoding_3a.py and deidentify_llm_outputs_4b.R, and
# before variable_recoding_5.R.
# Input:  data_cleaned/university_names_recoded_hashed.csv
#         data/interfax_top100_2020.csv
# Output: data_cleaned/university_matching_lookup_hashed.csv
#   Columns: uni_name_hash, uni_name_squished_hash, matched_name,
#            matched_rank, match_method
#
# The names that respondents typed are not in the input file. Each typed name
# is identified by two hashes (fingerprints of the text from which the text
# cannot be recovered; see text_hash_helpers.R), and this script carries them
# through to its output unchanged. The matching itself uses only the official
# name that the language model gave to the typed name.
#
# Requirements:
#   pip install pandas
#
# Usage (from the project root):
#   python3 university_matching_3b.py
###############################################################################
#
# =============================================================================
# GUIDE FOR READERS (written for R users who do not use Python much)
# =============================================================================
# Goal: for every university string typed by a respondent, decide whether it
# is one of the 100 best Russian universities in the Interfax 2020 ranking,
# and if so which one (and its rank). variable_recoding_5.R later uses this
# lookup to create "attended a top-100 / top-50 university" indicators.
#
# Why a second script? Script 3a used a language model to turn messy
# strings into official names. That step needs judgement. This step - "is
# this official name on the list?" - should NOT depend on judgement: it uses
# fixed, written rules that give the same answer every time and can be
# checked by reading the code. Splitting the two keeps the model's role
# limited and auditable.
#
# The matching problem: even official names are written differently in the
# survey and in the ranking ("им." vs "имени", «» vs "", "Российской
# Федерации" vs "РФ", ё vs е). So both sides are first "normalised" - reduced
# to a standard spelling - and then compared in three passes, stopping at
# the first that succeeds:
#   1. Manual aliases: a hand-written list of known name variants (a
#      university renamed, or its name commonly shortened).
#   2. Exact match of the normalised names.
#   3. Containment: one name appears inside the other (e.g. a branch campus
#      name containing the parent university's full name), with safeguards
#      against matching the wrong university.
# Deliberately NO "fuzzy" (approximate-similarity) matching: Russian
# university names are formulaic ("... государственный ... университет"), so
# two different universities can look very similar, and fuzzy matching
# would produce false matches.
#
# Python notes for R users:
#   re.sub(pattern, replacement, s) = gsub(pattern, replacement, s)
#   r"..." is a "raw" string, so backslashes in regex patterns stay as typed
#   (in R you would write "\\s" where Python writes r"\s").
#   "a in b" for two strings asks: does text a occur inside text b?
#   A function can return several values at once: return x, y, z, and the
#   caller unpacks them with a, b, c = f(...).
#   None is Python's "no value" (similar to NULL / NA here).
# =============================================================================

import re          # regular expressions (pattern matching in text)
import pandas as pd  # data frames

# ── Read inputs ─────────────────────────────────────────────────────────────

# Recoded names from Claude API (output of university_recoding_3a.py, with the
# typed names replaced by hashes by deidentify_llm_outputs_4b.R)
recoded = pd.read_csv("data_cleaned/university_names_recoded_hashed.csv")
print(f"Loaded {len(recoded)} recoded university strings")

# Interfax top-100 reference list
# (read only: the script never writes to data/). Columns used: rank,
# abbreviation, full_name.
top100 = pd.read_csv("data/interfax_top100_2020.csv")
print(f"Loaded {len(top100)} top-100 universities")

# ── Normalisation ───────────────────────────────────────────────────────────
# Aggressively normalise text to make formatting differences disappear while
# preserving the distinguishing content (city names, person names, type words).


def normalize(s):
    """Normalise a university name for comparison.

    Returns a lower-case string with standard quotes, dashes, spacing and
    abbreviations, so that two spellings of the same name become identical.
    Each line below replaces the current text s with a cleaned version.
    """
    # Lower case and trim spaces at both ends.
    s = s.lower().strip()
    # Any run of whitespace (spaces, tabs, line breaks; "\s+") -> one space.
    s = re.sub(r"\s+", " ", s)
    # Quote styles: «» → ""
    s = s.replace("«", '"').replace("»", '"')
    s = s.replace("\u201c", '"').replace("\u201d", '"')
    # ё → е
    s = s.replace("ё", "е")
    # Abbreviation expansions (BEFORE dot-space removal so word boundaries work)
    # "\b" means "word boundary", so "им." is replaced only when it is a word
    # on its own (not the end of a longer word). "\." is a literal dot.
    # E.g. "им. Ломоносова" -> "имени Ломоносова"; "проф." -> "профессора";
    # "акад." -> "академика".
    s = re.sub(r"\bим\.", "имени ", s)
    s = re.sub(r"\bпроф\.", "профессора ", s)
    s = re.sub(r"\bакад\.", "академика ", s)
    # "Российской Федерации" → "РФ"
    s = s.replace("российской федерации", "рф")
    # Dot-space in initials: "Н.И. П" → "Н.И.П"
    # Only collapse space after a dot that follows a single letter (initial)
    # The pattern captures a single letter at a word start "( ... )", then
    # ". "; the replacement "\1." puts back the captured letter and the dot
    # without the space. So "а. н. туполева" and "а.н.туполева" both become
    # "а.н.туполева".
    s = re.sub(r"(\b[а-яa-z])\. ", r"\1.", s)
    # Remove "(НИУ)" and "(национальный исследовательский университет)"
    s = re.sub(r"\(ниу\)", "", s)
    s = re.sub(r"\(национальный исследовательский университет\)", "", s)
    # Dash normalisation: — and – → -
    s = s.replace("—", "-").replace("–", "-")
    # Clean up whitespace after removals
    s = re.sub(r"\s+", " ", s).strip()
    return s


# ── Manual alias map ────────────────────────────────────────────────────────
# For universities whose recoded names differ substantially from the Interfax
# entry (not just formatting). Maps normalised recoded name fragments to
# Interfax abbreviation.
#
# This is a Python dictionary: on the left, a name as it looks AFTER
# normalize() (so lower case, standard quotes, "рф", etc.); on the right, the
# abbreviation used in the Interfax file, which is then used to look up the
# full Interfax name and rank. The entries were added by hand after reading
# the list of unmatched names printed at the end of this script.

MANUAL_ALIASES = {
    # МЭИ: Interfax full name is "...Московский энергетический институт",
    # but Claude recodes as "НИУ МЭИ"
    'национальный исследовательский университет "мэи"': "МЭИ",
    "московский энергетический институт": "МЭИ",
    # МИРЭА: recoded without the "МИРЭА -" prefix
    "российский технологический университет": "РТУ МИРЭА",
    # РУТ-МИИТ: recoded without "(МИИТ)"
    "российский университет транспорта": "РУТ-МИИТ",
    # Горный университет: name changed over time
    "санкт-петербургский горный университет": "СПбГорный Императрицы Екатерины II",
    'национальный минерально-сырьевой университет "горный"': "СПбГорный Императрицы Екатерины II",
    "санкт-петербургский горный университет императрицы екатерины ii": "СПбГорный Императрицы Екатерины II",
    # РУДН: name updated to include Лумумба
    "российский университет дружбы народов": "РУДН Лумумба",
    "российский университет дружбы народов имени патриса лумумбы": "РУДН Лумумба",
    # Сеченова variant
    "сеченовский университет": "1МГМУ Сеченова",
    # КНИТУ-КХТИ: often written without "(КХТИ)"
    "казанский национальный исследовательский технологический университет": "КНИТУ-КХТИ",
    # КНИТУ-КАИ: often without "(КАИ)" or with dash
    "казанский национальный исследовательский технический университет имени а.н.туполева": "КНИТУ-Туполева КАИ",
    "казанский национальный исследовательский технический университет имени а.н.туполева - каи": "КНИТУ-Туполева КАИ",
    # ЛЭТИ: Interfax has very long name; Claude may return shorter version
    'санкт-петербургский государственный электротехнический университет "лэти"': "ЛЭТИ",
    # МПГУ
    "московский педагогический государственный университет": "МПГУ",
    # МГСУ
    "московский государственный строительный университет": "МГСУ-МИСИ",
    "национальный исследовательский московский государственный строительный университет": "МГСУ-МИСИ",
    # ВГУЭС
    "владивостокский государственный университет": "ВВГУ-ВГУЭС",
    "владивостокский государственный университет экономики и сервиса": "ВВГУ-ВГУЭС",
    # СТАНКИН
    'московский государственный технологический университет "станкин"': "СТАНКИН",
    # НИУ ВШЭ: Interfax has quotes around "Высшая школа экономики"
    "национальный исследовательский университет высшая школа экономики": "НИУ ВШЭ",
    # РАНХиГС: full "Российской Федерации" normalises to "рф" so should match,
    # but add variant just in case
    "российская академия народного хозяйства и государственной службы при президенте рф": "РАНХиГС",
    # Герцена
    "российский государственный педагогический университет имени а.и.герцена": "РГПУ Герцена",
    # Самарский Королёва
    "самарский национальный исследовательский университет имени академика с.п.королева": "СамНИУ Королева",
    # ПГУПС
    "петербургский государственный университет путей сообщения императора александра i": "ПГУПС Императора Александра I",
    # ВлГУ Столетовых
    "владимирский государственный университет имени александра григорьевича и николая григорьевича столетовых": "ВлГУ Столетовых",
    # Косыгина: Interfax includes "(Технологии. Дизайн. Искусство)"
    "российский государственный университет имени а.н.косыгина": "РГУ Косыгина-МГУДТ",
    # Тимирязева: dash difference
    "российский государственный аграрный университет - мсха имени к.а.тимирязева": "РГАУ-МСХА Тимирязева",
    # Финансовый: Interfax capitalises "Университет"
    "финансовый университет при правительстве рф": "ФУ",
}


# ── Build normalised Interfax lookup ───────────────────────────────────────

# Two helper structures are built from the Interfax table so that matching
# is quick and simple:
#   abbr_to_info     : abbreviation -> {full name, rank}; used by the aliases.
#   interfax_entries : a list with one dictionary per ranked university,
#                      including its NORMALISED full name ("norm"), used by
#                      the exact and containment passes.
# iterrows() loops over the rows of a data frame; it yields (row number,
# row) pairs, and "_" is the Python convention for "a value we do not need".
# The rank is stored as text (str(...)) so it is written out exactly as it
# appears in the ranking file.

# Abbreviation → (full_name, rank) mapping
abbr_to_info = {}
for _, row in top100.iterrows():
    abbr = row["abbreviation"].strip()
    abbr_to_info[abbr] = {
        "full_name": row["full_name"].strip(),
        "rank": str(row["rank"]),
    }

# Normalised full name → index mapping for exact matching
interfax_entries = []
for _, row in top100.iterrows():
    interfax_entries.append({
        "full_name": row["full_name"].strip(),
        "abbreviation": row["abbreviation"].strip(),
        "rank": str(row["rank"]),
        "norm": normalize(row["full_name"]),
    })


# ── Matching function ───────────────────────────────────────────────────────

def match_against_interfax(cleaned_name):
    """
    Match a normalised university name against the Interfax top-100.
    Returns (matched_full_name, rank, method) or (None, None, None).

    Passes (first match wins):
      1. Manual alias map
      2. Exact match (normalised)
      3. Substring containment (either direction)
    """
    # Strings that script 3a flagged as not a university, or that have no
    # recoded name at all, cannot be matched: return three "no value"s.
    if cleaned_name in ("NOT_UNIVERSITY", "UNIDENTIFIABLE") or pd.isna(cleaned_name):
        return None, None, None

    # Put the survey name through the same cleaning as the Interfax names.
    norm = normalize(cleaned_name)

    # Pass 1: Manual alias map — check if the normalised name matches any alias
    if norm in MANUAL_ALIASES:
        abbr = MANUAL_ALIASES[norm]
        if abbr in abbr_to_info:
            info = abbr_to_info[abbr]
            return info["full_name"], info["rank"], "alias"

    # Also check if any alias key is a substring of the normalised name
    # (for cases like filials: "казанский филиал ... имени г.в.плеханова")
    # why ">= 25 characters": a short alias key could occur inside the name of
    # an unrelated institution; requiring a long key means only distinctive,
    # near-complete names count as "contained".
    for alias_key, abbr in MANUAL_ALIASES.items():
        if len(alias_key) >= 25 and alias_key in norm:
            if abbr in abbr_to_info:
                info = abbr_to_info[abbr]
                return info["full_name"], info["rank"], "alias"

    # Pass 2: Exact match after normalisation
    for entry in interfax_entries:
        if norm == entry["norm"]:
            return entry["full_name"], entry["rank"], "exact"

    # Pass 3: Substring containment
    # Words in the remainder that signal a DIFFERENT university — if the
    # recoded name contains the Interfax name but also one of these words,
    # reject the match (same logic as the R script's disqualifying_words).
    #
    # Example of the problem this solves: some ranked names are short and
    # generic, e.g. "санкт-петербургский государственный университет". The
    # answer "санкт-петербургский государственный университет
    # телекоммуникаций ..." contains that name but is a DIFFERENT
    # university. After removing the ranked name from the answer, whatever
    # is left over (the "remainder") is
    # checked for these word stems (медицин- = medical, путей сообщ- =
    # transport/railways, аграрн- = agricultural, педиатрич- = paediatric,
    # etc.); if one is present the match is rejected.
    # The words are stems (word beginnings), so "медицин" catches
    # "медицинский", "медицинского", and so on.
    disqualifying = [
        "медицин", "путей сообщ", "кино", "телевиден",
        "гражданск", "промышленных", "аэрокосмич",
        "культур", "педиатрич", "аграрн", "сельскохоз",
        "инженерных техн", "леса", "пищев", "ветеринар",
        "экономическ", "дизайн", "архитектур",
        "первый", "павлов", "опорный", "телекоммуникац",
        "приборостроен", "технологий и дизайн", "технологи",
        "гражданской авиац",
    ]

    # The ranked universities are checked in the order of the Interfax file;
    # the first acceptable match is returned.
    for entry in interfax_entries:
        # Interfax normalised name contained in recoded normalised name
        if entry["norm"] in norm:
            # If exact substring (no remainder), accept
            if norm == entry["norm"]:
                return entry["full_name"], entry["rank"], "substring"
            # Check remainder for disqualifying words
            remainder = norm.replace(entry["norm"], "").strip()
            # any(...) is TRUE if at least one disqualifying stem occurs in
            # the remainder (like any(str_detect(remainder, stems)) in R).
            if not any(d in remainder for d in disqualifying):
                return entry["full_name"], entry["rank"], "substring"
        # Recoded normalised name contained in Interfax (only if long enough
        # to be meaningful — avoid matching generic fragments)
        if len(norm) >= 25 and norm in entry["norm"]:
            return entry["full_name"], entry["rank"], "substring"

    # No pass succeeded: a real university, but not in the top 100.
    return None, None, None


# ── Apply matching ──────────────────────────────────────────────────────────

print("\nMatching normalised names against Interfax top-100...")

# Run the matching function on every string from script 3a and collect one
# result row per string. The two hashes of the typed string are kept as the
# key: variable_recoding_5.R hashes the answers in the survey data in the
# same way and finds them here.
results = []
for _, row in recoded.iterrows():
    matched_name, matched_rank, method = match_against_interfax(row["recoded_name"])
    results.append({
        "uni_name_hash": row["uni_name_hash"],
        "uni_name_squished_hash": row["uni_name_squished_hash"],
        "cleaned_name": row["recoded_name"],
        "matched_name": matched_name,
        "matched_rank": matched_rank,
        "match_method": method,
    })

uni_lookup = pd.DataFrame(results)

# ── Print diagnostics ───────────────────────────────────────────────────────
# Nothing below changes the results; it prints tables for a human to check:
# how many strings matched and by which pass, the matched strings in rank
# order (to spot wrong matches), and the first 60 university names that did
# NOT match (to spot top-100 universities that were missed and might need a
# new alias).

n_matched = uni_lookup["matched_name"].notna().sum()
print(f"\nTotal matched to top-100: {n_matched} out of {len(uni_lookup)}")

# Match method breakdown
if n_matched > 0:
    print("\nMatch method breakdown:")
    print(uni_lookup[uni_lookup["matched_name"].notna()]["match_method"].value_counts().to_string())

# Matched strings sorted by rank
matched_table = uni_lookup[uni_lookup["matched_name"].notna()].copy()
# Take the leading digits of the rank text and convert to a number, so the
# table sorts 2 before 10 (as text, "10" would sort before "2").
matched_table["rank_num"] = matched_table["matched_rank"].str.extract(r"^(\d+)").astype(float)
matched_table = matched_table.sort_values(["rank_num", "cleaned_name"])

print(f"\n--- Matched universities: {n_matched} strings ---")
print(
    matched_table[["cleaned_name", "matched_name", "matched_rank", "match_method"]]
    .to_string(index=False, max_rows=100)
)

# Unmatched universities (Claude identified as university but no Interfax match)
unmatched_unis = uni_lookup[
    (uni_lookup["matched_name"].isna()) &
    (~uni_lookup["cleaned_name"].isin(["NOT_UNIVERSITY", "UNIDENTIFIABLE"]))
].sort_values("cleaned_name")

print(f"\n--- Universities not in top-100: {len(unmatched_unis)} ---")
# Show unique cleaned names only (many raw strings map to the same cleaned name)
unique_unmatched = unmatched_unis.drop_duplicates(subset="cleaned_name")
print(f"    ({len(unique_unmatched)} unique names)")
print(unique_unmatched[["cleaned_name"]].head(60).to_string(index=False))

# ── Save outputs ────────────────────────────────────────────────────────────

# Output (read by variable_recoding_5.R)
# One row per typed string, identified by its two hashes;
# matched_name/matched_rank are empty if the string is not a top-100
# university.
uni_lookup[["uni_name_hash", "uni_name_squished_hash", "matched_name",
            "matched_rank", "match_method"]].to_csv(
    "data_cleaned/university_matching_lookup_hashed.csv", index=False
)

n_unmatched = uni_lookup["matched_name"].isna().sum()
print(f"\nSaved lookup to: data_cleaned/university_matching_lookup_hashed.csv")
print(f"Total rows: {len(uni_lookup)}")
print(f"  Matched to top-100: {n_matched}")
print(f"  Not matched: {n_unmatched}")
