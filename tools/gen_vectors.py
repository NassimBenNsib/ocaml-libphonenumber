"""Generate test/vectors.tsv: the expected results of parsing, validating and formatting
phone numbers, taken from the Python port of libphonenumber (`phonenumbers`).

The version of `phonenumbers` must match the metadata version in data/VERSION, so that both
sides read the same numbering plans:

    pip install phonenumbers==$(cat data/VERSION)
    python tools/gen_vectors.py
"""

import os
import random
import sys
import xml.etree.ElementTree as ET

import phonenumbers as pn
from phonenumbers import NumberParseException, PhoneNumberFormat as F, PhoneNumberType as T

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
VERSION = open(os.path.join(ROOT, "data", "VERSION")).read().strip()
if pn.__version__ != VERSION:
    sys.exit(f"phonenumbers {pn.__version__} does not match metadata {VERSION}")

TYPE_NAMES = {
    T.FIXED_LINE: "fixed_line", T.MOBILE: "mobile", T.FIXED_LINE_OR_MOBILE: "fixed_line_or_mobile",
    T.TOLL_FREE: "toll_free", T.PREMIUM_RATE: "premium_rate", T.SHARED_COST: "shared_cost",
    T.VOIP: "voip", T.PERSONAL_NUMBER: "personal_number", T.PAGER: "pager", T.UAN: "uan",
    T.VOICEMAIL: "voicemail", T.UNKNOWN: "unknown",
}
ERROR_NAMES = {
    NumberParseException.INVALID_COUNTRY_CODE: "invalid_country_code",
    NumberParseException.NOT_A_NUMBER: "not_a_number",
    NumberParseException.TOO_SHORT_AFTER_IDD: "too_short_after_idd",
    NumberParseException.TOO_SHORT_NSN: "too_short_nsn",
    NumberParseException.TOO_LONG: "too_long",
}
DESC_TAGS = ["fixedLine", "mobile", "pager", "tollFree", "premiumRate", "sharedCost",
             "personalNumber", "voip", "uan", "voicemail"]

# Hand-picked inputs: punctuation, prefixes, extensions, URIs, other digit sets, and errors.
CURATED = [
    ("US", "(650) 253-0000"), ("US", "650-253-0000 ext. 123"), ("US", "+1 650 253 0000"),
    ("US", "011 44 20 7031 3000"), ("US", "1-650-253-0000"), ("US", "650 253 0000 x123"),
    ("US", "1-800-FLOWERS"), ("US", "1 800 SIX-FLAG"), ("US", "tel:+1-650-253-0000"),
    ("US", "tel:253-0000;phone-context=+1-650"), ("US", "tel:+1-650-253-0000;ext=42"),
    ("US", "Tel: 650.253.0000"), ("US", "650 253 0000/x2"), ("US", "(530) 583-6985 x302/x2303"),
    ("US", "650-253-0000 #"), ("US", "650 253 0000,,42"), ("US", "650 253 0000;42"),
    ("US", "650-253-0000 - 503#"), ("US", "+1 650 253 0000 extension 7"),
    ("US", "＋１ ６５０ ２５３ ００００"), ("US", "650\u2010253\u20100000"), ("US", "650 253 0000 ｅｘｔ 9"),
    ("FR", "01 23 45 67 89"), ("FR", "00 44 20 7031 3000"), ("FR", "+33 (0)1 23 45 67 89"),
    ("FR", "0033 1 23 45 67 89"), ("FR", "06.12.34.56.78"), ("FR", "33 1 23 45 67 89"),
    ("GB", "020 7031 3000"), ("GB", "+44 (0) 20 7031 3000"), ("GB", "07700 900123"),
    ("GB", "7031 3000"), ("GB", "44 20 7031 3000"), ("GB", "0044 20 7031 3000"),
    ("DE", "030 123456"), ("DE", "+49 30 1234567"), ("DE", "(030) 1234-5678 Durchwahl 12"),
    ("DE", "030 1234567 доб. 89"), ("ES", "912 345 678 anexo 12"),
    ("IT", "02 1234 5678"), ("IT", "+39 06 1234 5678"), ("IT", "0039 06 1234 5678"),
    ("AR", "011 15 2345-6789"), ("AR", "+54 9 11 2345-6789"), ("AR", "0 11 2345-6789"),
    ("AR", "15 2345-6789"), ("AR", "+54 11 2345-6789"),
    ("MX", "044 55 1234 5678"), ("MX", "+52 1 55 1234 5678"), ("MX", "55 1234 5678"),
    ("BR", "(11) 91234-5678"), ("BR", "0 15 11 91234-5678"), ("BR", "+55 11 91234-5678"),
    ("TN", "71 234 567"), ("TN", "+216 20 123 456"), ("TN", "00216 20 123 456"),
    ("TN", "٢٠١٢٣٤٥٦"), ("TN", "۷۱۲۳۴۵۶۷"), ("TN", "216 20 123 456"),
    ("JP", "０３−１２３４−５６７８"), ("JP", "03-1234-5678"), ("JP", "010 81 3 1234 5678"),
    ("CN", "010 1234 5678"), ("CN", "+86 138 0013 8000"), ("IN", "+91 98765 43210"),
    ("IN", "098765 43210"), ("RU", "8 (495) 123-45-67"), ("RU", "8 10 44 20 7031 3000"),
    ("KZ", "+7 727 123 4567"), ("KZ", "8 727 123 4567"), ("AU", "(02) 1234 5678"),
    ("AU", "0011 44 20 7031 3000"), ("AU", "1300 123 456"), ("SG", "6123 4567"),
    ("CH", "+41 (0) 78 927 2696"), ("NZ", "03-331 6005"), ("NZ", "0800 123 456"),
    ("US", "+800 1234 5678"), (None, "+80012345678"), (None, "+44 20 7031 3000"),
    (None, "+1 (650) 253-0000 ext 456#"), (None, "+870 773 111 632"), (None, "+979 123456789"),
    (None, "+1 242 357 1234"), (None, "+1 416 555 0123"), (None, "+44 1624 123456"),
    (None, "+7 701 123 4567"), (None, "+39 06 6988 0000"), (None, "+262 269 61 2345"),
    (None, "+590 690 00 1234"), (None, "+212 650-123456"), (None, "+213 551 23 45 67"),
    ("us", "650 253 0000"),
    # Errors.
    ("US", "abc"), ("US", "12"), ("US", "+999 123 456"), (None, "650 253 0000"),
    ("ZZ", "123456"), ("US", "+1"), ("US", "0"), ("US", "123456789012345678901"),
    ("US", "1234567890123456789"), ("FR", "00 1"), ("US", "011"), ("US", "011 1"),
    ("US", "+  1 650 253 0000"), ("GB", "tel:;phone-context=abc"), ("US", "tel:1234;phone-context="),
    ("US", "tel:1234;phone-context=x..y"), ("US", ""), ("US", "   "), ("US", "+"),
    ("US", "1" * 251), ("US", "+0 123 456 789"), ("US", "+1 2"), (None, "+44"),
    ("US", "65"), ("FR", "1"), ("DE", "+49 30 1234 5678 9012 3456 78"),
    ("US", "+1 650 253 0000 é"), ("US", "650 253 0000 €"), ("US", "**650 253 0000"),
    ("001", "+800 1234 5678"), ("001", "800 1234 5678"),
    # Trailing punctuation of other scripts, digits beyond the BMP, letters that are also
    # punctuation (U+30FC), numeric symbols.
    (None, "+1 650 253 0000\u060c"), ("EG", "+20 2 2345 6789\u060c"), ("IN", "+91 98765 43210\u0964"),
    ("US", "650 253 0000\ufeff"), ("US", "650 253 0000\u061c"), ("US", "650 253 0000\u061f"),
    ("US", "650 253 0000\u061b"), ("US", "650 253 0000\u06d4"), ("US", "650 253 0000\u0589"),
    ("US", "650 253 0000\u1362"), ("US", "650 253 0000\u0e3f"), ("US", "650 253 0000\u058a"),
    ("US", "650 253 0000\u05be"), ("US", "650 253 0000\u1680"),
    ("US", "\U0001d7d4\U0001d7d3\U0001d7ce 253 0000"), ("US", "+1 650 253 \U0001d7ce\U0001d7ce\U0001d7ce\U0001d7ce"),
    ("GN", "\U0001e956\U0001e952\U0001e952 \U0001e951\U0001e952 \U0001e953\U0001e954 \U0001e955\U0001e956"),
    ("GN", "+224 \U0001e956\U0001e952\U0001e952 \U0001e951\U0001e952 \U0001e953\U0001e954 \U0001e955\U0001e956"),
    ("US", "650 253 0000 x12\u30fc"), ("JP", "03-1234-5678 x12\u30fc"), ("US", "650\u30fc253\u30fc0000"),
    ("US", "+1 650 253 0000\u2776"), ("US", "+1 650 253 0000\u2e2f"), ("US", "650 253 0000\u00b2"),
]


def territories():
    tree = ET.parse(os.path.join(ROOT, "data", "PhoneNumberMetadata.xml"))
    for t in tree.getroot().iter("territory"):
        examples = []
        for tag in DESC_TAGS:
            d = t.find(tag)
            if d is not None and d.find("exampleNumber") is not None:
                examples.append(d.find("exampleNumber").text.strip())
        yield t.get("id"), int(t.get("countryCode")), examples


def describe(region, text):
    try:
        n = pn.parse(text, region)
    except NumberParseException as e:
        return [ERROR_NAMES[e.error_type]] + [""] * 11
    return [
        "ok",
        str(n.country_code),
        pn.national_significant_number(n),
        n.extension or "",
        pn.format_number(n, F.E164),
        pn.format_number(n, F.INTERNATIONAL),
        pn.format_number(n, F.NATIONAL),
        pn.format_number(n, F.RFC3966),
        "true" if pn.is_valid_number(n) else "false",
        "true" if pn.is_possible_number(n) else "false",
        TYPE_NAMES[pn.number_type(n)],
        pn.region_code_for_number(n) or "",
    ]


def random_cases(regions, count=5000, seed=2026):
    """Seeded random inputs: digits with mixed punctuation, prefixes, letters, extensions
    and other digit sets, to reach parsing paths that example numbers do not."""
    rng = random.Random(seed)
    pieces = [" ", "-", ".", "(", ")", "/", "\u00a0", "\u2013", "\uff0d", "  ", "", "", ""]
    starts = ["", "", "", "+", "00", "011", "0", "+0", "++", "\uff0b", "tel:", "Tel. ", "8 10 "]
    exts = ["", "", "", "", " ext. 12", " x7", ";ext=99", " #", ",,5", " - 123#", " ext", " x"]
    digit_sets = [None, None, None, None, 0x0660, 0x06F0, 0xFF10]
    cases = []
    for _ in range(count):
        region = rng.choice(regions + [None, None])
        out = rng.choice(starts)
        if rng.random() < 0.5:
            cc = rng.choice(["1", "33", "44", "216", "54", "52", "39", "7", "49", "81", "86", "800", "979", "999"])
            out += cc + rng.choice(pieces)
        zero = rng.choice(digit_sets)
        for _ in range(rng.randint(1, 14)):
            d = rng.randint(0, 9)
            out += chr(zero + d) if zero else str(d)
            if rng.random() < 0.25:
                out += rng.choice(pieces)
        if rng.random() < 0.05:
            out += rng.choice(["FLOWERS", "ab", "CALLNOW", "é", "?", "!"])
        out += rng.choice(exts)
        cases.append((region, out))
    return cases


def main():
    cases = []
    regions = []
    for region, cc, examples in territories():
        if region != "001":
            regions.append(region)
        parse_region = None if region == "001" else region
        for nsn in examples:
            full = "+%d%s" % (cc, nsn)
            n = pn.parse(full)
            cases.append((parse_region, nsn if parse_region else full))
            cases.append((parse_region, pn.format_number(n, F.NATIONAL) if parse_region else full))
            cases.append((None, pn.format_number(n, F.INTERNATIONAL)))
            cases.append((None, pn.format_number(n, F.RFC3966)))
            if parse_region:
                cases.append((parse_region, nsn[:-1]))
                cases.append((parse_region, nsn + "0"))
            else:
                cases.append((None, full[:-1]))
                cases.append((None, full + "0"))
    cases += CURATED
    cases += random_cases(sorted(set(regions)), count=int(os.environ.get("RANDOM_COUNT", "5000")), seed=int(os.environ.get("RANDOM_SEED", "2026")))
    seen = set()
    out = ["# region\tinput\tstatus\tcc\tnsn\text\te164\tinternational\tnational\trfc3966"
           "\tvalid\tpossible\ttype\tregion_of"]
    for region, text in cases:
        if (region, text) in seen:
            continue
        seen.add((region, text))
        if "\t" in text or "\n" in text:
            raise ValueError(text)
        out.append("\t".join([region or "", text] + describe(region, text)))
    with open(os.path.join(ROOT, "test", "vectors.tsv"), "w", encoding="utf-8", newline="\n") as f:
        f.write("\n".join(out) + "\n")
    print(f"{len(out) - 1} vectors")


if __name__ == "__main__":
    main()
