#!/usr/bin/env bash
# Test fststat on a file with "special" fields that fststat handles
# differently from the normal case.
#
# The file contains seven records, in this order:
#   I64S  64-bit SIGNED   -> skipped with a "NOT SUPPORTED" message (fststat
#                            does not handle 64-bit integers; XDF cannot store
#                            them and reading them as 4-byte elements gives
#                            garbage)
#   PINF  REAL/32 +Inf    -> stats line with Inf mean/stdev + non-finite warning
#   NINF  REAL/32 -Inf    -> stats line with -Inf mean/stdev + non-finite warning
#   NANF  REAL/32 NaN     -> stats line with NaN mean/stdev + non-finite warning
#   AINF  REAL/32 all +Inf -> stats line with Inf mean/stdev + non-finite warning
#   ANAN  REAL/32 all NaN  -> stats line with NaN mean/stdev + non-finite warning
#   MIXN  REAL/32 NaN+Inf  -> stats line with NaN mean/stdev + non-finite warning
#
# Non-finite values are NOT skipped: they propagate into the mean/stdev, and
# any record whose mean is non-finite gets a single
# "Record contains non-finite values." warning.
#
# This test checks:
#   (a) I64S: the record is skipped with a "NOT SUPPORTED" message (no stats
#       line, no RMN error),
#   (b) PINF/NINF: a stats line is printed with Inf mean and its own
#       non-finite warning,
#   (c) NANF: a stats line is printed with NaN mean (NaN propagates) and its
#       own non-finite warning,
#   (d) AINF/ANAN/MIXN: a stats line is printed with the expected mean
#       (Inf / NaN / NaN) and its own warning,
#   (e) the process runs to completion (final "Status" banner present).
#
# Because fststat now prints each stats line and its warnings through the same
# (synchronized) logging channel, a record's warnings always appear right after
# its stats line, so each warning can be attributed to the correct record.
#
# The exit code is 0: the 64-bit integer record is skipped (not an error), and
# the non-finite records only produce warnings.
#
# Usage: 02_fststat_special.sh <fststat>

set -u

if [ $# -lt 1 ]; then
    echo "Need argument to specify the fststat executable"
    exit 1
fi
FSTSTAT="$1"

# Prefer the XDF file (works with both the 20.0 and 20.1 backends); fall back
# to the RSF file if only that one is present.
test_file_in=06_fststat_special_in.xdf
if [ ! -f "${test_file_in}" ] && [ -f 06_fststat_special_in.rsf ]; then
    test_file_in=06_fststat_special_in.rsf
fi
if [ ! -f "${test_file_in}" ]; then
    echo "Test FST file 06_fststat_special_in.{xdf,rsf} does not exist!"
    exit 1
fi

echo "FSTSTAT = ${FSTSTAT}"
echo "Input file = ${test_file_in}"

output=$("${FSTSTAT}" -fst "${test_file_in}" 2>&1)
rc=$?

pass=0
fail=0
ok()   { pass=$((pass + 1)); echo "PASS: $1"; }
bad()  { fail=$((fail + 1)); echo "FAIL: $1"; }

# Extract the stats line for a given nomvar (the first field of the line).
get_line() {
    echo "${output}" | awk -v nv="$1" '$1 == nv { print; exit }'
}

# Extract a record's stats line plus the warning lines that immediately follow
# it. This is only reliable because fststat now prints the stats line and its
# warnings through the same (synchronized) logging channel, so a record's
# warnings always come right after its stats line.
get_block() {
    echo "${output}" | awk -v nv="$1" '
        $1 == nv { found = 1; print; next }
        found && /^\(/ { print; next }
        found { exit }
    '
}

# The first token of the Mean: field (e.g. "0.200000E+01", "Infinity").
mean_field() { echo "$1" | sed -n 's/.* Mean:[[:space:]]*\([^ ]*\).*/\1/p'; }

# The first token of the StDev: field.
stdev_field() { echo "$1" | sed -n 's/.* StDev:[[:space:]]*\([^ ]*\).*/\1/p'; }

# True if the block contains the single non-finite warning.
has_nf_warning() { echo "$1" | grep -q "Record contains non-finite values."; }

echo "=== (a) I64S: 64-bit SIGNED -> skipped with a NOT SUPPORTED message ==="
line=$(get_line "I64S")
if [ -z "${line}" ]; then
    ok "no stats line for I64S (skipped)"
else
    bad "unexpected stats line for I64S"
    echo "    ${line}"
fi
if echo "${output}" | grep -q "SKIPPING 64-bit INTEGER RECORD"; then
    ok "'NOT SUPPORTED' skip message logged for I64S"
else
    bad "no 'NOT SUPPORTED' skip message for I64S"
fi

echo "=== (b) PINF/NINF: infinities -> Inf mean + non-finite warning ==="
for nv in PINF NINF; do
    line=$(get_line "${nv}")
    if [ -z "${line}" ]; then
        bad "no stats line for ${nv}"
        continue
    fi
    echo "    ${line}"
    mf=$(mean_field "${line}")
    if echo "${mf}" | grep -qi "inf"; then
        ok "${nv}: mean is Inf (${mf})"
    else
        bad "${nv}: mean is not Inf (got '${mf}')"
    fi
    block=$(get_block "${nv}")
    if has_nf_warning "${block}"; then
        ok "${nv}: its own non-finite warning is attached"
    else
        bad "${nv}: no non-finite warning attached to its stats line"
    fi
done

echo "=== (c) NANF: NaN -> NaN mean (NaN propagates) + non-finite warning ==="
line=$(get_line "NANF")
if [ -z "${line}" ]; then
    bad "no stats line for NANF"
else
    echo "    ${line}"
    # Mean of 1,2,3,NaN with NaN propagating: NaN
    mf=$(mean_field "${line}")
    if echo "${mf}" | grep -qi "nan"; then
        ok "NANF: mean is NaN (NaN propagates)"
    else
        bad "NANF: mean is not NaN (got '${mf}')"
    fi
    block=$(get_block "NANF")
    if has_nf_warning "${block}"; then
        ok "NANF: its own non-finite warning is attached"
    else
        bad "NANF: no non-finite warning attached to its stats line"
    fi
fi

echo "=== (d) AINF/ANAN/MIXN: all-non-finite records ==="
# AINF (all +Inf): mean and stdev are Inf.
line=$(get_line "AINF")
if [ -z "${line}" ]; then
    bad "no stats line for AINF"
else
    echo "    ${line}"
    mf=$(mean_field "${line}")
    if echo "${mf}" | grep -qi "inf"; then
        ok "AINF: mean is Inf (${mf})"
    else
        bad "AINF: mean is not Inf (got '${mf}')"
    fi
    block=$(get_block "AINF")
    if has_nf_warning "${block}"; then
        ok "AINF: its own non-finite warning is attached"
    else
        bad "AINF: no non-finite warning attached to its stats line"
    fi
fi
# ANAN (all NaN): mean and stdev are NaN.
line=$(get_line "ANAN")
if [ -z "${line}" ]; then
    bad "no stats line for ANAN"
else
    echo "    ${line}"
    mf=$(mean_field "${line}")
    if echo "${mf}" | grep -qi "nan"; then
        ok "ANAN: mean is NaN (${mf})"
    else
        bad "ANAN: mean is not NaN (got '${mf}')"
    fi
    block=$(get_block "ANAN")
    if has_nf_warning "${block}"; then
        ok "ANAN: its own non-finite warning is attached"
    else
        bad "ANAN: no non-finite warning attached to its stats line"
    fi
fi
# MIXN (NaN + Inf): NaN + Inf in the sum -> NaN mean, NaN stdev.
line=$(get_line "MIXN")
if [ -z "${line}" ]; then
    bad "no stats line for MIXN"
else
    echo "    ${line}"
    mf=$(mean_field "${line}")
    if echo "${mf}" | grep -qi "nan"; then
        ok "MIXN: mean is NaN (NaN + Inf sum is NaN)"
    else
        bad "MIXN: mean is not NaN (got '${mf}')"
    fi
    block=$(get_block "MIXN")
    if has_nf_warning "${block}"; then
        ok "MIXN: its own non-finite warning is attached"
    else
        bad "MIXN: no non-finite warning attached to its stats line"
    fi
fi

echo "=== (e) process ran to completion ==="
if echo "${output}" | grep -qE '^Status[[:space:]]*:'; then
    ok "final Status banner present"
else
    bad "final Status banner missing (did fststat crash?)"
fi
if [ ${rc} -eq 0 ]; then
    ok "exit code 0 (64-bit int skipped, non-finite records only warn)"
else
    bad "exit code ${rc} (expected 0)"
fi

echo
echo "Summary: ${pass} passed, ${fail} failed."
if [ "${fail}" -ne 0 ]; then
    echo "Some fststat special checks FAILED."
    exit 1
fi
echo "All fststat special checks passed."
exit 0
