#!/usr/bin/env bats

setup() {
	BATS_TMPDIR="$(mktemp -d)"
	BATS_BIN="$BATS_TMPDIR/bin"
	mkdir -p "$BATS_BIN"
	export BATS_BIN
	export PATH="$BATS_BIN:$PATH"
	export PRE_COMMIT="$BATS_BIN/prek"
	export PRE_COMMIT_CONFIG="config.yaml"
	mock git echo git
}

teardown() {
	rm -rf "$BATS_TMPDIR"
}

mock() {
	local command=$1
	shift
	cat >"$BATS_BIN/$command" <<-SCRIPT
		set -eu
		$@
	SCRIPT
	chmod +x "$BATS_BIN/$command"
}

# Given
#   a GitHub Actions PR pipeline (GITHUB_ACTIONS set, GITHUB_BASE_REF is the target branch)
# When
#   the script runs with no hook arguments
# Then
#   it compares from the target branch ref to HEAD with --show-diff-on-failure
@test "pr pipeline diffs against target branch" {
	export GITHUB_ACTIONS=true
	export GITHUB_BASE_REF=main

	mock prek 'echo prek "$@"'
	mock git 'if [[ "$1" == "rev-parse" ]]; then echo false; else echo git "$@"; fi'

	run "$SUT"

	[[ $status -eq 0 ]]
	[[ $output == *"Pull request pipeline, comparing to target branch: main"* ]]
	[[ $output == *"prek run -c config.yaml --from-ref origin/main --to-ref HEAD --show-diff-on-failure"* ]]
}

# Given
#   a GitHub Actions push pipeline (GITHUB_ACTIONS set, no GITHUB_BASE_REF, GITHUB_EVENT_BEFORE is set)
# When
#   the script runs with no hook arguments
# Then
#   it compares from the before SHA to HEAD with --show-diff-on-failure
@test "push pipeline diffs against before sha" {
	export GITHUB_ACTIONS=true
	export GITHUB_BASE_REF=
	export GITHUB_EVENT_BEFORE=abc123

	mock prek 'echo prek "$@"'
	mock git 'if [[ "$1" == "rev-parse" ]]; then echo false; else echo git "$@"; fi'

	run "$SUT"

	[[ $status -eq 0 ]]
	[[ $output == *"Branch pipeline, comparing to previous commit: abc123"* ]]
	[[ $output == *"prek run -c config.yaml --from-ref abc123 --to-ref HEAD --show-diff-on-failure"* ]]
}

# Given
#   a local (non-CI) run with no hook arguments
# When
#   the script runs
# Then
#   it runs hooks on all files
@test "manual run runs on all files" {
	unset GITHUB_ACTIONS

	mock prek 'echo prek "$@"'

	run "$SUT"

	[[ $status -eq 0 ]]
	[[ $output == *"Manual trigger, running hooks on all files"* ]]
	[[ $output == *"prek run -c config.yaml --all-files"* ]]
}

# Given
#   explicit hook ids passed as arguments
# When
#   the script runs
# Then
#   it runs only those hooks on files changed from HEAD
@test "explicit hooks run on changed files" {
	mock prek 'echo prek "$@"'
	mock git 'if [[ "$1" == "diff" ]]; then echo file.nix; else echo git "$@"; fi'

	run "$SUT" nixfmt deadnix

	[[ $status -eq 0 ]]
	[[ $output == *"Running hooks on changed files: nixfmt deadnix"* ]]
	[[ $output == *"prek run -c config.yaml nixfmt deadnix --files file.nix"* ]]
}
