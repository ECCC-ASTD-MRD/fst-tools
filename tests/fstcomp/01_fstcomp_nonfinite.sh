#!/usr/bin/env bash
# Test fstcomp's per-record comparison of two files that differ only in the
# data of their records.
#
# The two input files (08_fstcomp_nonfinite_{a,b}_in.rsf) contain the same
# seven records (identical metadata); only the data of some records differs:
#
#   SAME  identical data            -> control: must be reported as SAME
#   FINC  4 vs 9 (finite)           -> control: must be reported as DIFFERENT
#   NANF  4 vs NaN                  -> must be reported as DIFFERENT
#   INFF  4 vs +Inf                 -> must be reported as DIFFERENT
#   NINF  4 vs -Inf                 -> must be reported as DIFFERENT
#   NANV  NaN vs +Inf               -> must be reported as DIFFERENT
#   INNV  +Inf vs -Inf              -> must be reported as DIFFERENT
#
# fstcomp prints one line per record; a record whose data differs is marked
# with <nomvar> (angle brackets) instead of a plain, space-padded nomvar. The
# test checks that marker for every record, and that the exit code is 2
# (differences found; the last record, INNV, differs).
#
# Non-finite values are NOT special-cased per point: they propagate through
# the statistics (FP traps are disabled), so max_rel_err becomes NaN and the
# record is still reported as DIFFERENT (NaN <= errlim is false). Additionally,
# a record whose mean is non-finite logs a warning naming the file(s):
#   "Record in file A contains non-finite values"
#   "Record in file B contains non-finite values"
# Any non-finite element makes the mean non-finite, so the warning fires for exactly the records that
# contain a non-finite value. The test checks the warning is attached to each
# non-finite record and absent for the finite controls (SAME, FINC).
#
# This test also guards a former fstcomp bug: comparing a point where either
# value is non-finite (NaN or +/-Inf) used to be reported as "equal". It now
# passes.
#
# Usage: 01_fstcomp_nonfinite.sh <fstcomp>

set -u

if [ $# -lt 1 ]; then
    echo "Need argument to specify the fstcomp executable"
    exit 1
fi
FSTCOMP="$1"

file_a=08_fstcomp_nonfinite_a_in.rsf
file_b=08_fstcomp_nonfinite_b_in.rsf
for f in "${file_a}" "${file_b}"; do
    if [ ! -f "${f}" ]; then
        echo "Test FST file ${f} does not exist!"
        exit 1
    fi
done

echo "FSTCOMP = ${FSTCOMP}"
echo "Comparing ${file_a} vs ${file_b}"

output=$("${FSTCOMP}" -a "${file_a}" -b "${file_b}" -ecode 2>&1)
rc=$?

pass=0
fail=0
ok()   { pass=$((pass + 1)); echo "PASS: $1"; }
bad()  { fail=$((fail + 1)); echo "FAIL: $1"; }

# The stats line for a record, matched on the first field. A record whose
# data differs has its nomvar wrapped in angle brackets ("<NANF>"); an
# identical record has a plain, space-padded nomvar ("SAME").
get_line() {
    echo "${output}" | awk -v f="$1" '$1 == f { print; exit }'
}

# $1 = nomvar expected to be reported as DIFFERENT
check_diff() {
    local nv=$1 line
    line=$(get_line "<${nv}>")
    if [ -n "${line}" ]; then
        ok "${nv}: reported as DIFFERENT"
    else
        bad "${nv}: not reported as DIFFERENT"
        line=$(get_line "${nv}")
        [ -n "${line}" ] && echo "    ${line}"
    fi
}

# $1 = nomvar expected to be reported as SAME
check_same() {
    local nv=$1 line
    line=$(get_line "${nv}")
    if [ -n "${line}" ]; then
        ok "${nv}: reported as SAME"
    else
        bad "${nv}: not reported as SAME"
        line=$(get_line "<${nv}>")
        [ -n "${line}" ] && echo "    ${line}"
    fi
}

# Extract a record's stats line plus the lines that immediately follow it
# (warnings). Reliable because fstcomp logs the stats line and its warnings
# through the same (synchronized) channel, so a record's warnings always come
# right after its stats line. Warning lines start with "(WARNING)", not a
# space, so they must be matched explicitly. $1 = the first-field marker
# ("<NANF>" or "SAME").
get_block() {
    echo "${output}" | awk -v f="$1" '
        $1 == f { found = 1; print; next }
        found && (/^ / || /^\(/) { print; next }
        found { exit }
    '
}

# $1 = nomvar, $2 = "A" or "B": check the non-finite warning for that file is
# attached to the record's block.
check_warning() {
    local nv=$1 file=$2 block
    block=$(get_block "<${nv}>")
    if echo "${block}" | grep -q "Record in file ${file} contains non-finite values"; then
        ok "${nv}: 'file ${file}' non-finite warning attached"
    else
        bad "${nv}: no 'file ${file}' non-finite warning attached"
    fi
}

# $1 = nomvar: check NO non-finite warning is attached (finite control).
# Only the lines between this record's stats line and the NEXT record's stats
# line belong to it; a warning line directly after belongs to this record, but
# we must not swallow the next record's line (which starts with a space).
check_no_warning() {
    local nv=$1 block
    block=$(echo "${output}" | awk -v f="${nv}" '
        $1 == f { found = 1; next }
        found && /^\(/ { print; next }
        found { exit }
    ')
    if echo "${block}" | grep -q "contains non-finite values"; then
        bad "${nv}: unexpected non-finite warning"
        echo "${block}" | grep "contains non-finite values" | sed 's/^/    /'
    else
        ok "${nv}: no non-finite warning (finite record)"
    fi
}

echo "=== controls ==="
check_same SAME
check_diff FINC

echo "=== non-finite differences (should all be DIFFERENT) ==="
check_diff NANF
check_diff INFF
check_diff NINF
check_diff NANV
check_diff INNV

echo "=== non-finite warnings (A and B both contain a non-finite value) ==="
for nv in NANF INFF NINF NANV INNV; do
    check_warning "${nv}" A
    check_warning "${nv}" B
done

echo "=== no warnings for finite records ==="
check_no_warning SAME
check_no_warning FINC

echo "=== exit code ==="
if [ ${rc} -eq 2 ]; then
    ok "exit code 2 (differences found)"
else
    bad "exit code ${rc} (expected 2)"
fi

echo
echo "Summary: ${pass} passed, ${fail} failed."
if [ "${fail}" -ne 0 ]; then
    echo "Some fstcomp non-finite checks FAILED."
    exit 1
fi
echo "All fstcomp non-finite checks passed."
exit 0
