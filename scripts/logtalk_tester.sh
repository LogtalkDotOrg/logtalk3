#!/usr/bin/env bash

#############################################################################
##
##   Unit testing automation script
##   Last updated on December 29, 2026
##
##   This file is part of Logtalk <https://logtalk.org/>
##   SPDX-FileCopyrightText: 1998-2026 Paulo Moura <pmoura@logtalk.org>
##   SPDX-License-Identifier: Apache-2.0
##
##   Licensed under the Apache License, Version 2.0 (the "License");
##   you may not use this file except in compliance with the License.
##   You may obtain a copy of the License at
##
##       http://www.apache.org/licenses/LICENSE-2.0
##
##   Unless required by applicable law or agreed to in writing, software
##   distributed under the License is distributed on an "AS IS" BASIS,
##   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
##   See the License for the specific language governing permissions and
##   limitations under the License.
##
#############################################################################


set -o pipefail

function cleanup {
	pkill -9 -P $$
}
trap cleanup EXIT

print_version() {
	echo "$(basename "$0") 48.0"
	exit 0
}

operating_system=$(uname -s)

if [ "${operating_system:0:10}" == "MINGW32_NT" ] || [ "${operating_system:0:10}" == "MINGW64_NT" ] ; then
	# assume that we're running on Windows using the Git for Windows bash shell
	extension='.sh'
elif [ "$LOGTALKHOME" != "" ] && [ "$LOGTALKUSER" != "" ] && [ "$LOGTALKHOME" == "$LOGTALKUSER" ] ; then
	# assume that we're running Logtalk without using the installer scripts
	extension='.sh'
else
	extension=''
fi

# first, make sure that we don't peak Windows own timeout command, which is not usable for this purpose
if [[ "$(command -v timeout)" == *"System32"* ]] || [[ "$(command -v timeout)" == *"system32"* ]] ; then
	timeout_command=""
# second, look for GNU coreutils package timeout command
elif [ -x "$(command -v timeout)" ] && [[ "$(timeout --version)" == *"GNU coreutils"* ]] ; then
	timeout_command="timeout --foreground -s 9 -k 1.0s"
elif [ -x "$(command -v gtimeout)" ] && [[ "$(gtimeout --version)" == *"GNU coreutils"* ]] ; then
	timeout_command="gtimeout --foreground -s 9 -k 1.0s"
elif [ -x "$(command -v gnutimeout)" ] && [[ "$(gnutimeout --version)" == *"GNU coreutils"* ]] ; then
	timeout_command="gnutimeout --foreground -s 9 -k 1.0s"
# third, look for uutils coreutils
elif [ -x "$(command -v timeout)" ] && [[ "$(timeout --version)" == *"uutils coreutils"* ]] ; then
	timeout_command="timeout --foreground -s 9 -k 1.0s"
else
	timeout_command=""
fi

# default argument values

declare allargs
allargs="$@"
driver='tester'
dot=""
output='verbose'
highlight='auto'
if [ "${operating_system:0:10}" == "MINGW32_NT" ] || [ "${operating_system:0:10}" == "MINGW64_NT" ] ; then
	# assume that we're running on Windows using the Git for Windows bash shell and get the
	# current directory path using forward slashes for better Prolog backend compatibility
	base="$(pwd -W)"
else
	base="$PWD"
fi
level=""
exclude=""
include_only='false'
results="$base/logtalk_tester_logs"
mode='normal'
format='default'
coverage='none'
flag_goal="true"
initialization_goal="true"
wipe='false'
# disable timeouts to maintain backward compatibility
timeout=0
jobs=1
prefix="$HOME/"
audible_completion='false'
issue_server=""
issue_labels="bug"
url=""

# use GNU sed if available instead of BSD sed
if gsed --version >/dev/null 2>&1 ; then
	sed="gsed"
else
	sed="sed"
fi

format_default_goal="true"
format_tap_goal="logtalk_load(lgtunit(tap_report),[reload(skip)])"
format_xunit_goal="logtalk_load(lgtunit(xunit_report),[reload(skip)])"
format_xunit_net_v2_goal="logtalk_load(lgtunit(xunit_net_v2_report),[reload(skip)])"
format_ctrf_goal="logtalk_load(lgtunit(ctrf_report),[reload(skip)])"
format_subunit_v1_goal="logtalk_load(lgtunit(subunit_v1_report),[reload(skip)])"
format_subunit_v2_goal="logtalk_load(lgtunit(subunit_v2_report),[reload(skip)])"
format_goal=$format_default_goal

coverage_default_goal="true"
coverage_xml_goal="logtalk_load(lgtunit(coverage_report),[reload(skip)])"
coverage_cobertura_goal="logtalk_load(lgtunit(cobertura_report),[reload(skip)])"
coverage_lcov_goal="logtalk_load(lgtunit(lcov_report),[reload(skip)])"
coverage_sonar_goal="logtalk_load(lgtunit(sonar_report),[reload(skip)])"
coverage_goal=$coverage_default_goal

format_decimal() {
    local num=$1
    local places=$2
    LC_NUMERIC=C
	printf "%.${places}f" "$num"
}

print_count() {
	local count=$1 label=$2 suffix=$3
	if [ "$count" -eq 0 ] ; then
		printf '%s %s%s' "$count" "$label" "$suffix"
	else
		printf '%s%s %s%s%s' "$report_bold" "$count" "$label" "$report_reset" "$suffix"
	fi
}

print_test_counts() {
	print_count "$1" 'tests:' ' '
	print_count "$2" skipped ', '
	printf '%s passed, ' "$3"
	print_count "$4" failed ' ('
	print_count "$5" flaky ')'
	echo
}

# With mode=report, emit the counts first, followed by the unexpected sections.
expected_failures_awk='
	BEGIN {
		header["broken"] = "Unexpected broken"
		header["timedout"] = "Unexpected timedout"
		header["crashed"] = "Unexpected crashed"
		header["failed"] = "Unexpected failed tests"
	}
	{
		sub(/[ \t\r]+$/, "")
	}
	kind == "expected" {
		if ($0 == "" || $0 == "%" || substr($0, 1, 1) == "#") next
		if (substr($0, 1, 1) == "%") {
			if ($0 == "% Broken") section = "broken"
			else if ($0 == "% Timedout") section = "timedout"
			else if ($0 == "% Crashed") section = "crashed"
			else if ($0 == "% Failed tests") section = "failed"
			else {
				print "Error! Unknown section header in expected failures file: " $0
				error = 1
				exit
			}
			next
		}
		if (section == "") {
			print "Error! Expected failures file entry before any section header: " $0
			error = 1
			exit
		}
		if (section == "failed") sub(/ \[flaky\]$/, "")
		expected[section "\t" $0] = 1
		next
	}
	!($0 in seen) && !($0 in expected) {
		seen[$0] = 1
		tab = index($0, "\t")
		category = substr($0, 1, tab - 1)
		if (++unexpected[category] == 1) {
			if (n > 0) report[++n] = "%"
			report[++n] = "% " bold header[category] reset
		}
		report[++n] = substr($0, tab + 1)
	}
	END {
		if (error) exit 1
		if (mode == "report") {
			printf "%d %d %d %d\n", unexpected["crashed"], unexpected["broken"], unexpected["timedout"], unexpected["failed"]
			for (i = 1; i <= n; i++) print report[i]
			if (n > 0) print "%"
		}
	}
'

test_set_issue_entries() {
	grep -s -a -H "$1" -- *.errors | $sed "s/$1//" | $sed 's/.errors://' | $sed 's|__|/|g' | $sed "s|^$prefix||"
}

notify_completion() {
	status="$1"

	if [ "$audible_completion" != 'true' ] || [ ! -t 1 ] ; then
		return
	fi

	if [ "$status" -eq 0 ] ; then
		printf '\a'
		sleep 0.10
		printf '\a'
	else
		printf '\a'
		sleep 0.05
		printf '\a'
		sleep 0.05
		printf '\a'
		sleep 0.05
		printf '\a'
		sleep 0.05
		printf '\a'
	fi
}

run_testset() {
	unit=${1%/*}
	unit=${unit:-/}
	unit_basename=${unit##*/}
	unit_basename=${unit_basename:-/}
	unit_short=${unit#$prefix}
	cd "$unit" || exit 1
	if [ "$output" == 'verbose' ] ; then
		if [ -f "$unit/VERSION.packs" ] ; then
			echo -n "% $report_bold$unit_short$report_reset (pack version "
			echo -n "$(cat "$unit/VERSION.packs")"
			echo ")"
		else
			echo "% $report_bold$unit_short$report_reset"
		fi
	fi
	if [ -f "$driver.sh" ] ; then
		source "./$driver.sh" $allargs
		source_exit=$?
		if [ "$source_exit" -gt 0 ] ; then
			echo "%         source $driver.sh returned code $source_exit"
			exit 9
		fi
	fi
	# convert any forward slashes so that the derived file name is usable
	name=${unit////__}
	# also convert any colon if running on Windows systems so that the derived file name is usable
	name=${name/:/__}
	for test_mode in "${modes[@]}" ; do
		run_testset_mode "$name" "$test_mode"
	done
}

run_testset_mode() {
	local name="$1" test_mode="$2" report_directory="$unit"
	if [ "$mode" == 'all' ] ; then
		name="$name.$test_mode"
	fi
	report_goal="logtalk_load(lgtunit(automation_report),[reload(skip)]),set_logtalk_flag(test_results_directory,'$results'),set_logtalk_flag(test_unit_name,'$name')"
	if [ "$prefix" != "" ] ; then
		flag_goal="set_logtalk_flag(suppress_path_prefix,'$prefix')"
	else
		flag_goal="true"
	fi
	if [ "$issue_server" != "" ] ; then
		flag_goal="logtalk_load(issue_creator(loader)),set_logtalk_flag(issue_server,'$issue_server'),set_logtalk_flag(issue_labels,'$issue_labels'),$flag_goal"
	fi
	if [ "$url" != "" ] ; then
		flag_goal="set_logtalk_flag(tests_base_url,'$url'),$flag_goal"
	fi
	if [[ "$format" != "default" || "$coverage" != "none" ]] ; then
		if [ "$mode" == 'all' ] ; then
			report_directory="$results/$name"
			mkdir -p "$report_directory" || exit 1
		fi
		flag_goal="set_logtalk_flag(tests_report_directory,'$report_directory/'),$flag_goal"
	fi
	case "$test_mode" in
		optimal) tester_goal="$tester_optimal_goal"; mode_prefix="% (opt)   " ;;
		normal)  tester_goal="$tester_normal_goal";  mode_prefix="$normal_prefix" ;;
		debug)   tester_goal="$tester_debug_goal";   mode_prefix="% (debug) " ;;
	esac
	run_tests "$name" "$initialization_goal,$report_goal,$format_goal,$coverage_goal,$flag_goal,$seed_goal,$tester_goal"
	tests_exit=$?

	if [ "$tests_exit" -eq 0 ] && [ "$output" == 'verbose' ] && grep -q "tests skipped" "$results/$name.results" ; then
		echo "$mode_prefix${report_bold}skipped$report_reset"
	elif [ "$tests_exit" -eq 0 ] && [ "$output" == 'verbose' ] && grep -q "(not applicable)" "$results/$name.results" ; then
		echo "$mode_prefix${report_bold}not applicable$report_reset"
	elif [ "$tests_exit" -eq 0 ] && [ -f "$results/$name.totals" ] && [ "$output" == 'verbose' ] ; then
		while read -r line ; do
			IFS=$'\t' read -r row_kind row_object row_total row_skipped row_passed row_failed row_flaky duration row_extra <<< "$line"
			echo -n "$mode_prefix"
			print_test_counts "$row_total" "$row_skipped" "$row_passed" "$row_failed" "$row_flaky"
			echo -n '%         completed tests from object '
			echo -n "$row_object"
			echo " in $(format_decimal "$duration" 3) seconds"
		done < <(grep '^object' "$results/$name.totals")
		clause_coverage="$(grep "^coverage" "$results/$name.totals" | cut -f 2)"
		if [ $clause_coverage == 'n/a' ] ; then
			echo "%         clause coverage n/a"
		else
			echo "%         clause coverage $(format_decimal "${clause_coverage%?}" 3)%"
		fi
	elif [ "$tests_exit" -eq 5 ] ; then
		if [ "$output" == 'verbose' ] ; then
			echo "$mode_prefix${report_bold}broken$report_reset"
		fi
		ensure_format_report "$report_directory" "$unit_basename" "Broken"
	elif [ "$tests_exit" -eq 137 ] || [ "$tests_exit" -eq 124 ] ; then
		if [ "$output" == 'verbose' ] ; then
			echo "$mode_prefix${report_bold}timeout$report_reset"
		fi
		echo "LOGTALK_TIMEOUT" >> "$results/$name.errors"
		ensure_format_report "$report_directory" "$unit_basename" "Timeout"
	elif [ "$tests_exit" -ne 0 ] ; then
		if [ "$output" == 'verbose' ] ; then
			echo "$mode_prefix${report_bold}crash$report_reset"
		fi
		echo "LOGTALK_CRASH" >> "$results/$name.errors"
		ensure_format_report "$report_directory" "$unit_basename" "Crash"
	fi
	if [ $coverage == 'xml' ] ; then
		if [ -d "$LOGTALKUSER" ] ; then
			cp "$LOGTALKUSER/tools/lgtunit/coverage_report.dtd" "$report_directory/" || true
			cp "$LOGTALKUSER/tools/lgtunit/coverage_report.xsl" "$report_directory/" || true
		elif [ -d "$LOGTALKHOME" ] ; then
			cp "$LOGTALKHOME/tools/lgtunit/coverage_report.dtd" "$report_directory/" || true
			cp "$LOGTALKHOME/tools/lgtunit/coverage_report.xsl" "$report_directory/" || true
		fi
	fi
	return 0
}

run_tests() {
	name="$1"
	goal="$2"
	if [ ${#args[@]} -eq 0 ] ; then
		if [ "$timeout_command" != "" ] && [ $timeout -ne 0 ] ; then
			$timeout_command $timeout $logtalk_call "$goal" < /dev/null > "$results/$name.results" 2> "$results/$name.errors"
		else
			$logtalk_call "$goal" < /dev/null > "$results/$name.results" 2> "$results/$name.errors"
		fi
	else
		if [ "$timeout_command" != "" ] && [ $timeout -ne 0 ] ; then
			$timeout_command $timeout $logtalk_call "$goal" -- "${args[@]}" < /dev/null > "$results/$name.results" 2> "$results/$name.errors"
		else
			$logtalk_call "$goal" -- "${args[@]}" < /dev/null > "$results/$name.results" 2> "$results/$name.errors"
		fi
	fi
	exit=$?
	if grep -q "Likely bug in the backend Prolog compiler. Please file a bug report." "$results/$name.errors"; then
		echo "LOGTALK_BROKEN" >> "$results/$name.errors"
		return 5
	elif [ $exit -eq 0 ] && ! grep -q "(not applicable)" "$results/$name.results" && ! grep -q -s "^object" "$results/$name.totals" && ! grep -q "tests skipped" "$results/$name.results"; then
		echo "LOGTALK_BROKEN" >> "$results/$name.errors"
		return 5
	fi
	return $exit
}

ensure_format_report() {
	directory="$1"
	name="$2"
	error="$3"
	short=$(echo "$unit" | $sed "s|^$prefix||")
	if [ "$format" == "xunit" ] ; then
		timestamp=$(date +"%Y-%m-%dT%H:%M:%S")
		echo "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" > "$directory/xunit_report.xml"
		echo "<testsuites>" >> "$directory/xunit_report.xml"
		echo "<testsuite package=\"$short/\" name=\"$short/tests.lgt\" tests=\"0\" errors=\"1\" failures=\"0\" skipped=\"0\" time=\"0\" timestamp=\"$timestamp\" id=\"0\">" >> "$directory/xunit_report.xml"
		echo "<testcase classname=\"tests\" name=\"$name\" time=\"0\">" >> "$directory/xunit_report.xml"
		echo "<failure message=\"$error\" type=\"$error\">$error</failure>" >> "$directory/xunit_report.xml"
		echo "</testcase>" >> "$directory/xunit_report.xml"
		echo "</testsuite>" >> "$directory/xunit_report.xml"
		echo "</testsuites>" >> "$directory/xunit_report.xml"
	elif [ "$format" == "xunit_net_v2" ] ; then
		run_date=$(date +"%Y-%m-%d")
		run_time=$(date +"%H:%M:%S")
		echo "<?xml version=\"1.0\" encoding=\"UTF-8\"?>" > "$directory/xunit_report.xml"
		echo "<assemblies>" >> "$directory/xunit_report.xml"
		echo "<assembly name=\"$short/tests.lgt::tests\" config-file=\"$short/tests.lgt\" test-framework=\"lgtunit\" run-date=\"$run_date\" run-time=\"$run_time\" time=\"0\" total=\"0\" errors=\"1\" failures=\"1\" skipped=\"0\">" >> "$directory/xunit_report.xml"
		echo "<errors>" >> "$directory/xunit_report.xml"
		echo "<error type=\"$error\" name=\"$error\">" >> "$directory/xunit_report.xml"
		echo "<failure exception-type=\"$error\">" >> "$directory/xunit_report.xml"
		echo "<message><![CDATA[$error]]></message>" >> "$directory/xunit_report.xml"
		echo "</failure>" >> "$directory/xunit_report.xml"
		echo "</error>" >> "$directory/xunit_report.xml"
		echo "</errors>" >> "$directory/xunit_report.xml"
		# hack for Allure ignoring the "errors" tag
		echo "<collection name=\"$short/tests.lgt::tests\" time=\"0\" total=\"1\" passed=\"0\" failed=\"1\" skipped=\"0\">" >> "$directory/xunit_report.xml"
		echo "<test name=\"$name::tests\" type=\"$short/tests.lgt::tests\" method=\"$name\" time=\"0\" result=\"Fail\">" >> "$directory/xunit_report.xml"
		echo "<failure exception-type=\"$error\">" >> "$directory/xunit_report.xml"
		echo "<message><![CDATA[$error]]></message>" >> "$directory/xunit_report.xml"
		echo "</failure>" >> "$directory/xunit_report.xml"
		echo "</test>" >> "$directory/xunit_report.xml"
		echo "</collection>" >> "$directory/xunit_report.xml"
		echo "</assembly>" >> "$directory/xunit_report.xml"
		echo "</assemblies>" >> "$directory/xunit_report.xml"
	elif [ "$format" == "tap" ] ; then
		echo "TAP version 13" > "$directory/tap_report.xml"
		echo "Bail out! $unit $error" >> "$directory/tap_report.xml"
	elif [ "$format" == "ctrf" ] ; then
		timestamp_ms=$(($(date +%s) * 1000))
		echo "{" > "$directory/ctrf_report.json"
		echo "  \"reportFormat\": \"CTRF\"," >> "$directory/ctrf_report.json"
		echo "  \"specVersion\": \"1.0.0\"," >> "$directory/ctrf_report.json"
		echo "  \"results\": {" >> "$directory/ctrf_report.json"
		echo "    \"tool\": {\"name\": \"lgtunit\"}," >> "$directory/ctrf_report.json"
		echo "    \"summary\": {" >> "$directory/ctrf_report.json"
		echo "      \"tests\": 1," >> "$directory/ctrf_report.json"
		echo "      \"passed\": 0," >> "$directory/ctrf_report.json"
		echo "      \"failed\": 1," >> "$directory/ctrf_report.json"
		echo "      \"skipped\": 0," >> "$directory/ctrf_report.json"
		echo "      \"pending\": 0," >> "$directory/ctrf_report.json"
		echo "      \"other\": 0," >> "$directory/ctrf_report.json"
		echo "      \"start\": $timestamp_ms," >> "$directory/ctrf_report.json"
		echo "      \"stop\": $timestamp_ms," >> "$directory/ctrf_report.json"
		echo "      \"duration\": 0" >> "$directory/ctrf_report.json"
		echo "    }," >> "$directory/ctrf_report.json"
		echo "    \"tests\": [" >> "$directory/ctrf_report.json"
		echo "      {\"name\": \"$name\", \"suite\": [\"$short/tests.lgt\"], \"status\": \"failed\", \"duration\": 0, \"filePath\": \"$short/tests.lgt\", \"line\": 0, \"message\": \"$error\", \"trace\": \"$error\"}" >> "$directory/ctrf_report.json"
		echo "    ]" >> "$directory/ctrf_report.json"
		echo "  }" >> "$directory/ctrf_report.json"
		echo "}" >> "$directory/ctrf_report.json"
	elif [ "$format" == "subunit_v1" ] ; then
		echo "test: $name [$short/tests.lgt]" > "$directory/subunit_v1_report.txt"
		echo "error: $name [$error]" >> "$directory/subunit_v1_report.txt"
	elif [ "$format" == "subunit_v2" ] ; then
		# fallback placeholder report for broken/timeout/crash runs
		printf "subunit_v2_error:%s:%s\n" "$name" "$error" > "$directory/subunit_v2_report.bin"
	fi
}

usage_help() {
	echo
	echo "This script automates running unit tests found in the current directory and"
	echo "recursively in its sub-directories by scanning by default for \"tester.lgt\""
	echo "and \"tester.logtalk\" source files. In case of failed unit tests or test set"
	echo "errors, this script returns a non-zero exit code. When a \"tester.sh\" file"
	echo "exists in the tests directory, the file is sourced before running the tests."
	echo "The \"tester.sh\" file is sourced with all the parameters passed to the script."
	echo "The timeout option requires availability of the GNU coreutils timeout command."
	echo
	echo "Usage:"
	echo "  $(basename "$0") -p prolog [-o output] [-y highlighting] [-m mode] [-f format] [-d results] [-t timeout] [-j jobs] [-n driver] [-s prefix] [-b tracker] [-u url] [-c report] [-l level] [-e exclude] [-i options] [-g goal] [-r seed] [-k file] [-w] [-z] [-- arguments]"
	echo "  $(basename "$0") -v"
	echo "  $(basename "$0") -h"
	echo
	echo "Required arguments:"
	echo "  -p backend Prolog compiler"
	echo "     (valid values are b, ciao, cx, eclipse, gnu, gnunc, ji, xvm, sicstus, shumway, shumwaync, swi, swipack, tau, trealla, xsb, and yap)"
	echo
	echo "Optional arguments:"
	echo "  -v print version of $(basename "$0")"
	echo "  -o output (valid values are verbose, minimal, and quiet; default is $output)"
	echo "  -y highlighting (valid values are auto, always, and never; default is auto)"
	echo "     auto uses bold on terminals unless NO_COLOR is non-empty or TERM is dumb"
	echo "  -m compilation mode (default is $mode)"
	echo "     (valid values are optimal, normal, debug, and all)"
	echo "  -f format for writing the test results (default is $format)"
	echo "     (valid values are default, tap, xunit, xunit_net_v2, ctrf, subunit_v1, and subunit_v2)"
	echo "  -d directory to store the test logs (default is ./logtalk_tester_logs)"
	echo "  -t timeout in seconds for running each test set (default is $timeout; i.e. disabled)"
	echo "  -j maximum number of concurrent test set processes (default is $jobs)"
	echo "  -n name of the test driver and sourced files (minus file name extensions; default is $driver)"
	echo "  -s suppress path prefix (default is $prefix)"
	echo "  -b bug report server (valid values are azure, gitea, github, gitlab, jira, and linear; no default; requires -u option)"
	echo "  -u base URL to generate links to test files (no default)"
	echo "  -c code coverage report (default is $coverage)"
	echo "     (valid values are none, xml, cobertura, lcov, and sonar)"
	echo "  -l directory depth level to look for test sets (default is to recurse into all sub-directories)"
	echo "     (level 1 means current directory only)"
	echo "  -e exclude directories matching a POSIX-extended regular expression"
	echo "     (prefix with '^' to include only matching directories)"
	echo "  -i integration script command-line options (no default)"
	echo "  -g initialization goal (default is $initialization_goal)"
	echo "  -r random generator starting seed (no default)"
	echo "  -k file listing expected failed tests and broken, timedout, and crashed test sets"
	echo "     (expected issues ignored when computing the exit status; no default)"
	echo "  -w wipe default scratch directories (.lgt_tmp and lgt_tmp) once before running any test sets"
	echo "  -z audible completion notification (two chimes on exit 0, five otherwise; default is off)"
	echo "  -- arguments to be passed to the tests (no default)"
	echo "  -h help"
	echo
}

while getopts "vzp:o:y:m:f:d:t:j:n:s:b:u:c:l:e:g:r:i:k:wh" option; do
	case $option in
		z) audible_completion='true';;
		v) print_version;;
		p) p_arg="$OPTARG";;
		o) o_arg="$OPTARG";;
		y) highlight="$OPTARG";;
		m) m_arg="$OPTARG";;
		f) f_arg="$OPTARG";;
		d) d_arg="$OPTARG";;
		t) t_arg="$OPTARG";;
		j) j_arg="$OPTARG";;
		n) n_arg="$OPTARG";;
		s) s_arg="$OPTARG";;
		b) b_arg="$OPTARG";;
		u) u_arg="$OPTARG";;
		c) c_arg="$OPTARG";;
		l) l_arg="$OPTARG";;
		e) e_arg="$OPTARG";;
		i) i_arg="$OPTARG";;
		g) g_arg="$OPTARG";;
		r) r_arg="$OPTARG";;
		k) k_arg="$OPTARG";;
		w) wipe='true';;
		h) usage_help; exit 0;;
		*) usage_help; exit 1;;
	esac
done

shift $((OPTIND - 1))
args=("$@")

if [ "$p_arg" == "" ] ; then
	echo "Error! Backend Prolog compiler not specified!" >&2
	usage_help
	exit 1
elif [ "$p_arg" == "b" ] ; then
	prolog='B-Prolog'
	logtalk=bplgt$extension
	logtalk_call="$logtalk $i_arg -g"
elif [ "$p_arg" == "ciao" ] ; then
	prolog='Ciao Prolog'
	logtalk=ciaolgt$extension
	logtalk_call="$logtalk $i_arg -e"
elif [ "$p_arg" == "cx" ] ; then
	prolog='CxProlog'
	logtalk=cxlgt$extension
	logtalk_call="$logtalk $i_arg --goal"
elif [ "$p_arg" == "eclipse" ] ; then
	prolog='ECLiPSe'
	logtalk=eclipselgt$extension
	logtalk_call="$logtalk $i_arg -e"
elif [ "$p_arg" == "gnu" ] ; then
	prolog='GNU Prolog'
	logtalk=gplgt$extension
	logtalk_call="$logtalk $i_arg --query-goal"
elif [ "$p_arg" == "gnunc" ] ; then
	prolog='GNU Prolog (native code)'
	logtalk=gplgtnc
	logtalk_call="$logtalk $i_arg --query-goal"
elif [ "$p_arg" == "ji" ] ; then
	prolog='JIProlog'
	logtalk=jiplgt$extension
	logtalk_call="$logtalk $i_arg -n -g"
elif [ "$p_arg" == "xvm" ] ; then
	prolog='XVM'
	logtalk=xvmlgt$extension
	logtalk_call="$logtalk $i_arg -g"
	case "$i_arg" in
		*"--standard-top-level"*) dot=".";;
		*"--custom-top-level"*) dot="?";;
		*) dot=".";;
	esac
elif [ "$p_arg" == "sicstus" ] ; then
	prolog='SICStus Prolog'
	logtalk=sicstuslgt$extension
	logtalk_call="$logtalk $i_arg --goal"
	dot="."
elif [ "$p_arg" == "shumway" ] ; then
	prolog='Shumway Prolog'
	logtalk=shumwaylgt$extension
	logtalk_call="$logtalk $i_arg -g"
elif [ "$p_arg" == "shumwaync" ] ; then
	prolog='Shumway Prolog (native code)'
	logtalk=shumwaylgtnc$extension
	logtalk_call="$logtalk $i_arg -g"
elif [ "$p_arg" == "swi" ] ; then
	prolog='SWI-Prolog'
	logtalk=swilgt$extension
	logtalk_call="$logtalk $i_arg -g"
elif [ "$p_arg" == "swipack" ] ; then
	prolog='SWI-Prolog (pack)'
	logtalk=swipl
	logtalk_call="$logtalk $i_arg -g"
elif [ "$p_arg" == "tau" ] ; then
	prolog='Tau Prolog'
	logtalk=taulgt$extension
	logtalk_call="$logtalk $i_arg -g"
	dot="."
elif [ "$p_arg" == "trealla" ] ; then
	prolog='Trealla Prolog'
	logtalk=tplgt$extension
	logtalk_call="$logtalk $i_arg -g"
elif [ "$p_arg" == "xsb" ] ; then
	prolog='XSB'
	logtalk=xsblgt$extension
	logtalk_call="$logtalk $i_arg -e"
	dot="."
elif [ "$p_arg" == "yap" ] ; then
	prolog='YAP'
	logtalk=yaplgt$extension
	logtalk_call="$logtalk $i_arg -g"
elif [ "$p_arg" != "" ] ; then
	echo "Error! Unsupported backend Prolog compiler: $p_arg" >&2
	usage_help
	exit 1
elif [ ! "$(command -v $logtalk)" ] ; then
	echo "Error! $logtalk integration script for $prolog not found." >&2
	echo "       Check that its directory is in your execution path." >&2
	exit 1
fi

if [ "$o_arg" == "verbose" ] ; then
	output='verbose'
elif [ "$o_arg" == "minimal" ] ; then
	output='minimal'
elif [ "$o_arg" == "quiet" ] ; then
	output='quiet'
elif [ "$o_arg" != "" ] ; then
	echo "Error! Unknown output verbosity: $o_arg" >&2
	usage_help
	exit 1
fi

if [[ "$highlight" != auto && "$highlight" != always && "$highlight" != never ]] ; then
	echo "Error! Unknown highlighting mode: $highlight" >&2
	usage_help
	exit 1
fi

# Resolve auto before redirecting parallel workers to their console files.
report_reset='' report_bold=''
if [[ "$output" != quiet && ( "$highlight" == always || ( "$highlight" == auto && -t 1 && -z "$NO_COLOR" && "$TERM" != dumb ) ) ]] ; then
	report_reset=$'\033[0m'
	report_bold=$'\033[1m'
fi

if [ "$m_arg" == "optimal" ] ; then
	mode='optimal'
elif [ "$m_arg" == "normal" ] ; then
	mode='normal'
elif [ "$m_arg" == "debug" ] ; then
	mode='debug'
elif [ "$m_arg" == "all" ] ; then
	mode='all'
elif [ "$m_arg" != "" ] ; then
	echo "Error! Unknown compilation mode: $m_arg" >&2
	usage_help
	exit 1
fi

if [ "$f_arg" == "default" ] ; then
	format='default'
	format_goal=$format_default_goal
elif [ "$f_arg" == "tap" ] ; then
	format='tap'
	format_goal=$format_tap_goal
elif [ "$f_arg" == "xunit" ] ; then
	format='xunit'
	format_goal=$format_xunit_goal
elif [ "$f_arg" == "xunit_net_v2" ] ; then
	format='xunit_net_v2'
	format_goal=$format_xunit_net_v2_goal
elif [ "$f_arg" == "ctrf" ] ; then
	format='ctrf'
	format_goal=$format_ctrf_goal
elif [ "$f_arg" == "subunit_v1" ] ; then
	format='subunit_v1'
	format_goal=$format_subunit_v1_goal
elif [ "$f_arg" == "subunit_v2" ] ; then
	format='subunit_v2'
	format_goal=$format_subunit_v2_goal
elif [ "$f_arg" != "" ] ; then
	echo "Error! Unknown format: $f_arg" >&2
	usage_help
	exit 1
fi

if [ "$c_arg" == "none" ] ; then
	coverage='none'
	coverage_goal=$coverage_default_goal
elif [ "$c_arg" == "xml" ] ; then
	coverage='xml'
	coverage_goal=$coverage_xml_goal
elif [ "$c_arg" == "cobertura" ] ; then
	coverage='cobertura'
	coverage_goal=$coverage_cobertura_goal
elif [ "$c_arg" == "lcov" ] ; then
	coverage='lcov'
	coverage_goal=$coverage_lcov_goal
elif [ "$c_arg" == "sonar" ] ; then
	coverage='sonar'
	coverage_goal=$coverage_sonar_goal
elif [ "$c_arg" != "" ] ; then
	echo "Error! Unknown coverage report: $c_arg" >&2
	usage_help
	exit 1
fi

if [ "$d_arg" != "" ] ; then
	results=$(realpath "$d_arg" 2>/dev/null || echo "$d_arg")
fi

if [ "$t_arg" != "" ] ; then
	timeout="$t_arg"
fi

if [ "$j_arg" != "" ] ; then
	if [[ "$j_arg" =~ ^[1-9][0-9]*$ ]] ; then
		jobs="$j_arg"
	else
		echo "Error! Jobs must be an integer equal or greater than 1: $j_arg" >&2
		usage_help
		exit 1
	fi
fi

if [ "$s_arg" != "" ] ; then
	prefix="$s_arg"
fi

if [ "$b_arg" != "" ] ; then
	if [ "$u_arg" == "" ] ; then
		echo "Error! Issue tracker option (-b) requires the base URL (-u) option" >&2
		usage_help
		exit 1
	fi
	issue_server="$(echo "$b_arg" | cut -d':' -f1)"
	if [ "$issue_server" != "azure" ] && [ "$issue_server" != "gitea" ] && [ "$issue_server" != "github" ] && [ "$issue_server" != "gitlab" ] && [ "$issue_server" != "jira" ] && [ "$issue_server" != "linear" ] ; then
		echo "Error! Issue tracker server must be either github, gitlab, azure, gitea, jira, or linear: $b_arg" >&2
		usage_help
		exit 1
	fi
	labels="$(echo "$b_arg" | cut -d':' -f2)"
	if [ "$labels" != "" ] && [ "$labels" != "$issue_server" ] ; then
		issue_labels="$labels"
	fi
fi

if [ "$u_arg" != "" ] ; then
    if [[ ! "$u_arg" =~ ^https?:// ]] ; then
        echo "Error! Base URL must start with http:// or https://" >&2
        usage_help
        exit 1
    fi
    url="$u_arg"
fi

if [ "$n_arg" != "" ] ; then
	driver="$n_arg"
fi

if [ "$l_arg" != "" ] ; then
	if [[ "$l_arg" =~ ^[1-9][0-9]*$ ]] ; then
		level="-maxdepth $l_arg"
	else
		echo "Error! Level must be an integer equal or greater than 1: $l_arg" >&2
		usage_help
		exit 1
	fi
fi

if [ "$e_arg" != "" ] ; then
	exclude="$e_arg"
	if [ "${exclude:0:1}" == "^" ] ; then
		include_only='true'
		exclude="${exclude#^}"
	fi
fi

if [ "$g_arg" != "" ] ; then
	initialization_goal="$g_arg"
fi

if [ "$r_arg" != "" ] ; then
	seed_goal="logtalk_load(arbitrary(loader)),type::set_seed($r_arg)"
else
	seed_goal="true"
fi

expected_failures=""
if [ "$k_arg" != "" ] ; then
	if [[ "$k_arg" == /* || "$k_arg" =~ ^[A-Za-z]:[/\\] ]] ; then
		expected_failures="$k_arg"
	else
		expected_failures="$base/$k_arg"
	fi
	if [ ! -f "$expected_failures" ] || [ ! -r "$expected_failures" ] ; then
		echo "Error! Expected failures file not found or not readable: $k_arg" >&2
		usage_help
		exit 1
	fi
	if ! expected_failures_error=$(awk "$expected_failures_awk" kind=expected "$expected_failures") ; then
		echo "$expected_failures_error" >&2
		usage_help
		exit 1
	fi
fi

if [ "$p_arg" == "swipack" ] ; then
	initialization_goal="use_module(library(logtalk)),$initialization_goal"
fi

if [ "$timeout_command" == "" ] ; then
	echo "Warning! Timeout support not available. The timeout option will be ignored." >&2
fi

versions_goal="logtalk_load(library(tester_versions)),halt$dot"

if [ "$mode" == 'all' ] ; then
	modes=(optimal normal debug)
	normal_prefix="% (norm)  "
else
	modes=("$mode")
	normal_prefix="%         "
fi

tester_optimal_goal="set_logtalk_flag(optimize,on),logtalk_load($driver),halt$dot"
tester_normal_goal="logtalk_load($driver),halt$dot"
tester_debug_goal="set_logtalk_flag(debug,on),logtalk_load($driver),halt$dot"

mkdir -p "$results"
rm -f "$results"/*.results
rm -f "$results"/*.errors
rm -f "$results"/*.totals
rm -f "$results"/errors.all
rm -f "$results"/tester_versions.txt

start_time=$(date +%s)

if [ "$output" != 'quiet' ] ; then
	start_date=$(eval date \"+%Y-%m-%d %H:%M:%S\")
	echo "% Batch testing started @ $start_date"
	echo "%"
	$logtalk_call $versions_goal > "$results"/tester_versions.txt 2> /dev/null
	git_sha=''
	if [ -n "$LOGTALKHOME" ] && [ -e "$LOGTALKHOME/.git" ] && command -v git > /dev/null 2>&1 ; then
		git_sha=$(git -C "$LOGTALKHOME" rev-parse --short HEAD 2> /dev/null) || git_sha=''
	fi
	if [ -n "$git_sha" ] ; then
		grep -a "Logtalk version:" "$results"/tester_versions.txt | $sed "s/$/ (git $git_sha)/"
	else
		grep -a "Logtalk version:" "$results"/tester_versions.txt
	fi
	grep -a "Prolog version:" "$results"/tester_versions.txt | $sed "s/Prolog/$prolog/"
	grep -a "OS version:" "$results"/tester_versions.txt
	echo "%"
fi

declare drivers_file
declare testsets
if [ "$exclude" == "" ] ; then
	drivers_file=$(mktemp)
	find -L "$base" $level -type f \( -name "$driver.lgt" -or -name "$driver.logtalk" \) -print0 | LC_ALL=C sort -z > "$drivers_file"
	find_exit=$?
elif [ "$include_only" == "true" ] ; then
	if [ "$operating_system" == "Darwin" ] ; then
		drivers_file=$(mktemp)
		find -L -E "$base" $level -type f -regex "$exclude" \( -name "$driver.lgt" -or -name "$driver.logtalk" \) -print0 | LC_ALL=C sort -z > "$drivers_file"
		find_exit=$?
	else
		drivers_file=$(mktemp)
		find -L "$base" $level -type f -regextype posix-extended -regex "$exclude" \( -name "$driver.lgt" -or -name "$driver.logtalk" \) -print0 | LC_ALL=C sort -z > "$drivers_file"
		find_exit=$?
	fi
elif [ "$operating_system" == "Darwin" ] ; then
	drivers_file=$(mktemp)
	find -L -E "$base" $level -type f -not -regex "$exclude" \( -name "$driver.lgt" -or -name "$driver.logtalk" \) -print0 | LC_ALL=C sort -z > "$drivers_file"
	find_exit=$?
else
	drivers_file=$(mktemp)
	find -L "$base" $level -type f -regextype posix-extended -not -regex "$exclude" \( -name "$driver.lgt" -or -name "$driver.logtalk" \) -print0 | LC_ALL=C sort -z > "$drivers_file"
	find_exit=$?
fi

if [ "$find_exit" -gt 0 ] ; then
	echo "%         find command returned code $find_exit"
	rm -f "$drivers_file"
	exit 11
fi

testsets=$(tr -cd '\0' < "$drivers_file" | wc -c | tr -d ' ')

if  [ "$testsets" -eq 0 ] ; then
	rm -f "$drivers_file"
	if [ "$output" != 'quiet' ] ; then
		echo "% 0 test sets: 0 completed, 0 skipped, 0 broken, 0 timedout, 0 crashed"
		echo "% 0 tests: 0 skipped, 0 passed, 0 failed"
	fi
	exit 0
fi

# Single top-level wipe of scratch directories. Respects -l depth limit.
if [ "$wipe" == 'true' ] ; then
	find -L "$base" $level -type d \( -name '.lgt_tmp' -o -name 'lgt_tmp' \) -prune -exec rm -rf {} + 2>/dev/null || true
fi

if [ "$jobs" -eq 1 ] ; then
	if [ "$output" == 'verbose' ] ; then
		while IFS= read -r -d '' file; do
			run_testset "$file"
			echo "%"
		done < "$drivers_file"
	elif [ "$output" == 'minimal' ] ; then
		counter=1
		while IFS= read -r -d '' file; do
			echo -ne "% Running $testsets test sets: "
			echo -ne "$counter"'\r'
			run_testset "$file"
			((counter++))
		done < "$drivers_file"
		echo
	else
		while IFS= read -r -d '' file; do
			run_testset "$file"
		done < "$drivers_file"
	fi
else
	declare -a job_pids
	declare -a job_names
	completed=0
	active_jobs=0

	reap_completed_jobs() {
		local any_reaped=0
		for i in "${!job_pids[@]}"; do
			pid="${job_pids[$i]}"
			[ -z "$pid" ] && continue

			if ! kill -0 "$pid" 2>/dev/null ; then
				if ! wait "$pid" ; then
					if ! grep -q -s -a -E 'LOGTALK_(TIMEOUT|CRASH|BROKEN)' "$results/${job_names[$i]}.errors" ; then
						echo "LOGTALK_CRASH" >> "$results/${job_names[$i]}.errors"
					fi
				fi

				if [ "$output" == 'verbose' ] ; then
					if [ -f "$results/${job_names[$i]}.console" ] ; then
						cat "$results/${job_names[$i]}.console"
						echo "%"
						rm -f "$results/${job_names[$i]}.console"
					fi
				fi

				job_pids[$i]=""
				((completed++))
				((active_jobs--))
				any_reaped=1

				if [ "$output" == 'minimal' ] ; then
					echo -ne "% Running $testsets test sets: "
					echo -ne "$completed"'\r'
				fi
			fi
		done

		return $any_reaped
	}
	counter=1
	while IFS= read -r -d '' file; do
		unit=${file%/*}
		unit=${unit:-/}
		name=${unit////__}
		name=${name/:/__}
		while [ "$active_jobs" -ge "$jobs" ]; do
			reap_completed_jobs
			if [ "$active_jobs" -ge "$jobs" ] ; then
				sleep 0.05
			fi
		done
		reap_completed_jobs
		if [ "$output" == 'minimal' ] ; then
			echo -ne "% Running $testsets test sets: "
			echo -ne "$counter"'\r'
		fi
		if [ "$output" == 'verbose' ] ; then
			(run_testset "$file") > "$results/$name.console" 2>&1 &
		else
			(run_testset "$file") > /dev/null 2>&1 &
		fi
		job_pids+=("$!")
		job_names+=("$name")
		((active_jobs++))
		((counter++))
	done < "$drivers_file"

	while [ "$completed" -lt "$testsets" ]; do
		reap_completed_jobs
		if [ "$completed" -lt "$testsets" ] ; then
			sleep 0.05
		fi
	done

	if [ "$output" == 'minimal' ] ; then
		echo
	fi
fi

rm -f "$drivers_file"

cd "$results" || exit 1
# Each driver runs its modes sequentially in one worker. Count each run in the summary.
testsets=$((testsets * ${#modes[@]}))
read -r testsetskipped timeouts crashed broken < <(awk '
	kind == "results" {
		if (/tests skipped/) skipped++
		if (/\(not applicable\)/) skipped++
		next
	}
	{
		if (/LOGTALK_TIMEOUT/) timeouts++
		if (/LOGTALK_CRASH/) crashed++
		if (/LOGTALK_BROKEN/) broken++
	}
	END { printf "%.0f %.0f %.0f %.0f\n", skipped, timeouts, crashed, broken }
' kind=results <(cat -- *.results) kind=errors <(cat -- *.errors))
testsetruns=$((testsets-testsetskipped-timeouts-crashed-broken))

totals_files=(./*.totals)
[ -e "${totals_files[0]}" ] || totals_files=(/dev/null)
# duration fields are only printed when there are durations; unit names come last as they may contain spaces
IFS=$'\t' read -r skipped passed failed flaky min_duration max_duration mean_duration median_duration fastest_unit slowest_unit < <(
	stats_prefix="$prefix" awk -F'\t' '
		function unit_name(file,    name, prefix) {
			name = file
			sub(/.*\//, "", name)
			sub(/\.totals$/, "", name)
			gsub(/__/, "/", name)
			prefix = ENVIRON["stats_prefix"]
			if (prefix != "" && index(name, prefix) == 1) name = substr(name, length(prefix) + 1)
			return name
		}
		$1 == "object" {
			skipped += $4
			passed += $5
			failed += $6
			flaky += $7
			# a test set may run several test objects or a parametric test object
			if ($8 != "") {
				if (!(FILENAME in sum)) order[++n] = FILENAME
				sum[FILENAME] += $8
			}
		}
		END {
			printf "%d\t%d\t%d\t%d", skipped, passed, failed, flaky
			if (n > 0) {
				total = 0
				for (i = 1; i <= n; i++) {
					d = sum[order[i]]
					total += d
					if (i == 1 || d <= min) { min = d; fastest = order[i] }
					if (i == 1 || d >= max) { max = d; slowest = order[i] }
					j = i - 1
					while (j >= 1 && vals[j] > d) {
						vals[j + 1] = vals[j]
						j--
					}
					vals[j + 1] = d
				}
				if (n % 2 == 1) median = vals[int(n / 2) + 1]
				else median = (vals[n / 2] + vals[n / 2 + 1]) / 2
				printf "\t%.10f\t%.10f\t%.10f\t%.10f\t%s\t%s", min, max, total / n, median, unit_name(fastest), unit_name(slowest)
			}
			printf "\n"
		}
	' "${totals_files[@]}" 2>/dev/null
)
total=$((skipped+passed+failed))

if [ "$output" == 'quiet' ] ; then
	exec 4>&1 1>/dev/null
fi

if [ "$output" == 'minimal' ] ; then
	echo "%"
fi

if grep -q -s -a -h '^!' -- *.errors || grep -q -s -a -h '^!' -- *.results || grep -q -s -a -h '^\*' -- *.errors || grep -q -s -a -h '^\*' -- *.results ; then
	echo "% ${report_bold}Compilation errors/warnings and failed unit tests$report_reset"
	echo "% (compilation errors/warnings might be expected depending on the test)"
	echo "%"
	grep -s -a -h '^!' -- *.errors | $sed 's/.errors//' | tee -a errors.all
	grep -s -a -h '^!' -- *.results | $sed 's/.results//' | tee -a errors.all
	grep -s -a -h '^\*' -- *.errors | $sed 's/.errors//' | tee -a errors.all
	grep -s -a -h '^\*' -- *.results | $sed 's/.results//' | tee -a errors.all
fi
if grep -q -s -a 'tests skipped' -- *.results || grep -q -s -a '(not applicable)' -- *.results ; then
	echo "% ${report_bold}Skipped test sets$report_reset"
	grep -s -a 'tests skipped' -- *.results | $sed 's/% tests skipped//' | $sed 's/.results://' | $sed 's|__|/|g' | $sed "s|^$prefix||"
	grep -s -a '(not applicable)' -- *.results | $sed 's/(not applicable)//' | $sed 's/.results://' | $sed 's|__|/|g' | $sed "s|^$prefix||"
	echo "%"
fi
if grep -q -s -a 'LOGTALK_BROKEN' -- *.errors; then
	echo "% ${report_bold}Broken$report_reset"
	test_set_issue_entries LOGTALK_BROKEN
	echo "%"
fi
if grep -q -s -a 'LOGTALK_TIMEOUT' -- *.errors; then
	echo "% ${report_bold}Timedout$report_reset"
	test_set_issue_entries LOGTALK_TIMEOUT
	echo "%"
fi
if grep -q -s -a 'LOGTALK_CRASH' -- *.errors; then
	echo "% ${report_bold}Crashed$report_reset"
	test_set_issue_entries LOGTALK_CRASH
	echo "%"
fi
if grep -s -q '^skipped' -- *.totals; then
	echo "% ${report_bold}Skipped tests$report_reset"
	for file in *.totals; do
		if grep -s -q '^skipped' "$file"; then
			grep '^skipped' "$file" | cut -f 2,3 | $sed "s|^$prefix||" | $sed "s|\t| - |"
		fi
	done
	echo "%"
fi
if grep -s -q '^failed' -- *.totals; then
	echo "% ${report_bold}Failed tests$report_reset"
	for file in *.totals; do
		if grep -s -q '^failed' "$file"; then
			grep '^failed' "$file" | cut -f 2,3 | $sed "s|^$prefix||" | $sed "s|\t| - |"
		fi
	done
	echo "%"
fi

unexpected_crashed=$crashed
unexpected_broken=$broken
unexpected_timeouts=$timeouts
unexpected_failures=$((failed - flaky))
if [ "$expected_failures" != "" ] ; then
	{
		read -r unexpected_crashed unexpected_broken unexpected_timeouts unexpected_failures
		cat
	} < <(
		{
			test_set_issue_entries LOGTALK_BROKEN | awk '{ print "broken\t" $0 }'
			test_set_issue_entries LOGTALK_TIMEOUT | awk '{ print "timedout\t" $0 }'
			test_set_issue_entries LOGTALK_CRASH | awk '{ print "crashed\t" $0 }'
			grep -s -h '^failed' -- *.totals | grep -v ' \[flaky\]$' | cut -f 2,3 | $sed "s|^$prefix||" | $sed "s|\t| - |" | awk '{ print "failed\t" $0 }'
		} | awk -v mode=report -v bold="$report_bold" -v reset="$report_reset" "$expected_failures_awk" kind=expected "$expected_failures" kind=actual -
	)
fi

echo -n "% $report_bold$testsets test sets:$report_reset $testsetruns completed, "
print_count "$testsetskipped" skipped ', '
print_count "$broken" broken ', '
print_count "$timeouts" timedout ', '
print_count "$crashed" crashed ''
echo
echo -n "% "
print_test_counts "$total" "$skipped" "$passed" "$failed" "$flaky"

end_time=$(date +%s)
runtime=$((end_time - start_time))
hours=$((runtime / 3600))
minutes=$(( (runtime % 3600) / 60 ))
seconds=$((runtime % 60))

end_date=$(eval date \"+%Y-%m-%d %H:%M:%S\")
echo "%"
echo "% Batch testing ended @ $end_date"
echo "% Batch run took $report_bold$(printf '%dh:%02dm:%02ds' $hours $minutes $seconds)$report_reset"
if [ "$testsets" -gt 1 ] && [ -n "$fastest_unit" ] ; then
	echo "%"
	echo "% Fastest test set: $fastest_unit ($(format_decimal "$min_duration" 3) seconds)"
	echo "% Slowest test set: $slowest_unit ($(format_decimal "$max_duration" 3) seconds)"
	if [ -n "$mean_duration" ] ; then
		echo "% Mean test set runtime: $(format_decimal "$mean_duration" 3) seconds"
		echo "% Median test set runtime: $(format_decimal "$median_duration" 3) seconds"
	fi
fi

if [ "$output" == 'quiet' ] ; then
	exec 1>&4 4>&-
fi

if [ "$unexpected_crashed" -gt 0 ] ; then
	exit_code=7
elif [ "$unexpected_broken" -gt 0 ] ; then
	exit_code=5
elif [ "$unexpected_timeouts" -gt 0 ] ; then
	exit_code=3
elif [ "$unexpected_failures" -gt 0 ] ; then
	exit_code=1
else
	exit_code=0
fi

notify_completion "$exit_code"

exit "$exit_code"
