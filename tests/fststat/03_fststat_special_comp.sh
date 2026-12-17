#!/usr/bin/env bash
# Compare the RSF and XDF files generated for the `fststat` "special" test's
# non-finite records (07_fststat_special_nf_in.{rsf,xdf}) with fstcomp.
#
# Both files contain the same six non-finite REAL/32 records (+Inf, -Inf, NaN,
# all-Inf, all-NaN, and NaN+Inf). The 64-bit SIGNED record from the full
# special file is deliberately excluded: XDF cannot read 64-bit integers back,
# so it would make the two files differ (and is not a bug — 64-bit ints are
# simply unsupported in XDF).
#
# fstcomp's contract for NaN: NaN values are never considered equal (IEEE),
# so a record containing NaN is ALWAYS reported as different, even when the
# two files hold identical NaN data. Records containing only
# infinities (no NaN) compare fine: +Inf == +Inf, -Inf == -Inf.
#
# Expected result: exit code 2, with NANF, ANAN and MIXN (the records with
# NaN) marked <DIFFERENT> and PINF, NINF, AINF (infinities only) reported
# identical. Each non-finite record also logs a "contains non-finite values"
# warning for the file(s) whose data is non-finite.
#
# This test also guards a former fstcomp crash: comparing this file pair used
# to abort with a "floating invalid" error. It now passes.
#
# Usage: 03_fststat_special_comp.sh <fstcomp>

set -u

if [ $# -lt 1 ]; then
    echo "Need argument to specify the fstcomp executable"
    exit 1
fi
FSTCOMP="$1"

file_rsf=07_fststat_special_nf_in.rsf
file_xdf=07_fststat_special_nf_in.xdf
for f in "${file_rsf}" "${file_xdf}"; do
    if [ ! -f "${f}" ]; then
        echo "Test FST file ${f} does not exist!"
        exit 1
    fi
done

echo "FSTCOMP = ${FSTCOMP}"
echo "Comparing ${file_rsf} vs ${file_xdf}"

output=$("${FSTCOMP}" -a "${file_rsf}" -b "${file_xdf}" -ecode 2>&1)
rc=$?

pass=0
fail=0
ok()   { pass=$((pass + 1)); echo "PASS: $1"; }
bad()  { fail=$((fail + 1)); echo "FAIL: $1"; }

# The stats line for a record, matched on the first field. A record reported
# as different has its nomvar wrapped in angle brackets ("<NANF>"); an
# identical record has a plain, space-padded nomvar ("PINF").
get_line() {
    echo "${output}" | awk -v f="$1" '$1 == f { print; exit }'
}

# Extract a record's stats line plus the warning lines that immediately follow
# it. Warning lines start with "(WARNING)", not a space, so they must be
# matched explicitly. $1 = the nomvar WITHOUT angle brackets (the stats line
# is found by the caller via get_line, so the marker form is handled there).
get_block_after() {
    local line=$1
    echo "${line}"
    echo "${output}" | awk -v line="${line}" '
        index($0, line) == 1 { found = 1; next }
        found && /^\(/ { print; next }
        found { exit }
    '
}

# $1 = nomvar expected to be reported as DIFFERENT (contains NaN)
check_diff() {
    local nv=$1 line
    line=$(get_line "<${nv}>")
    if [ -n "${line}" ]; then
        ok "${nv}: reported as DIFFERENT (NaN never compares equal)"
    else
        bad "${nv}: not reported as DIFFERENT"
        line=$(get_line "${nv}")
        [ -n "${line}" ] && echo "    ${line}"
    fi
}

# $1 = nomvar expected to be reported as identical (infinities only)
check_same() {
    local nv=$1 line
    line=$(get_line "${nv}")
    if [ -n "${line}" ]; then
        ok "${nv}: reported as identical (Inf compares equal to Inf)"
    else
        bad "${nv}: not reported as identical"
        line=$(get_line "<${nv}>")
        [ -n "${line}" ] && echo "    ${line}"
    fi
}

echo "=== NaN records: always DIFFERENT, even when identical ==="
check_diff NANF
check_diff ANAN
check_diff MIXN

echo "=== infinity-only records: identical ==="
check_same PINF
check_same NINF
check_same AINF

echo "=== non-finite warnings ==="
# Every record here contains non-finite values in BOTH files, so each record's
# block must carry both warnings. The stats line may be marked with angle
# brackets (DIFFERENT records), so locate it with get_line first, then collect
# the warning lines that follow it.
for nv in PINF NINF NANF AINF ANAN MIXN; do
    line=$(get_line "${nv}")
    if [ -z "${line}" ]; then
        line=$(get_line "<${nv}>")
    fi
    if [ -z "${line}" ]; then
        bad "${nv}: no stats line found"
        continue
    fi
    block=$(get_block_after "${line}")
    if echo "${block}" | grep -q "Record in file A contains non-finite values" \
       && echo "${block}" | grep -q "Record in file B contains non-finite values"; then
        ok "${nv}: both A and B non-finite warnings attached"
    else
        bad "${nv}: missing A and/or B non-finite warning"
    fi
done

echo "=== exit code ==="
if [ ${rc} -eq 2 ]; then
    ok "exit code 2 (NaN records flagged as different)"
else
    # Exit codes > 128 mean the process died from a signal (crash).
    if [ ${rc} -gt 128 ]; then
        bad "fstcomp crashed (exit code ${rc}, signal $((rc - 128)))"
    else
        bad "exit code ${rc} (expected 2: NaN records must be flagged)"
    fi
fi

echo
echo "Summary: ${pass} passed, ${fail} failed."
if [ "${fail}" -ne 0 ]; then
    echo "Some fststat special-comp checks FAILED."
    exit 1
fi
echo "All fststat special-comp checks passed."
exit 0
