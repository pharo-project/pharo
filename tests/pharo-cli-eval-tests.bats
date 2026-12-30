#!/usr/bin/env bats

load test_helper.bash

setup() {
  setup-workdir
}

teardown() {
  kill-process-or-process-group
  teardown-workdir
}

@test "eval --help prints help" {
  run_pharo eval --help
  assert_success
  assert_output --partial "Usage: evaluate [--help] [--save] [--keepAlive] [--no-quit] [--rename <NAME>] [<EXPR>]"
  assert_line --partial  "--help      Prints this documentation"
}

# @test "eval without valid Smalltalk expression exits with error" {
#   run_pharo eval
#   assert_success
#   assert_line --index 0 "Usage: eval [--help] [--save] [ --no-quit ] <smalltalk expression>"
#   assert_line --index 1 --regexp "--help[[:blank:]]+list this help message"
# }

@test "eval can evaluate a valid Smalltalk expression and quit" {
  run_pharo eval 3 + 5
  assert_success
  assert_output "8"
}

@test "eval can evaluate a valid Smalltalk expression from a file and quit" {
  echo "Transcript show: 'Hello World!'; newLine" > "$WORKDIR/test-code.st"
  run_pharo eval "$WORKDIR/test-code.st"
  assert_success
  assert_line "Hello World!"
}

@test "eval outputs error if any when evaluating a valid Smalltalk expression with runtime error" {
  run_pharo eval 1 / 0
  assert_failure
  assert_line --index 0 --regexp "[[:blank:]]*ZeroDivide"
  assert_line --index 1 --regexp "[[:blank:]]*SmallInteger>>/"
}

@test "eval outputs error if any when evaluating an invalid Smalltalk expression" {
  run_pharo eval 1 := .
  assert_failure
  assert_line --index 0 --regexp "[[:blank:]]*Syntax Error on line 1: 'End of statement expected'"
  assert_line --index 2 --regexp "[[:blank:]]*1: 1 := ."
  assert_line --index 3 --partial "_^_"
}

@test "eval with --no-quit keeps the image alive" {
  run_pharo_in_backgroud eval --no-quit 42
  # Give it a moment to start
  sleep 2

  assert_is_running $pid
}

@test "eval does not save if flag --save absent" {
  copy_image "test-save.image"
  run_pharo eval "Smalltalk at: #Point put: 123."
  assert_success

  run_pharo eval "Smalltalk at: #Point"
  assert_success
  refute_line "123"
}

@test "eval --save preserves changes in the image" {
  copy_image "test-save.image"
  run_pharo eval --save "Smalltalk at: #MyGlobal put: 123."
  assert_success

  # Check that the evaluation of the previous script has been persisted
  run_pharo eval "Smalltalk at: #MyGlobal"
  assert_success
  assert_line "123"
}

@test "eval --rename --save saves into the renamed image without modifying the original" {
  copy_image "test-rename-orig.image"
  run_pharo eval --rename renamed-target --save "Smalltalk at: #RenamedGlobal put: 456."
  assert_success
  assert_file_exists "$WORKDIR/renamed-target.image"
  assert_file_exists "$WORKDIR/renamed-target.changes"

  run_pharo eval "Smalltalk includesKey: #RenamedGlobal"
  assert_success
  assert_line "false"

  IMAGE="$WORKDIR/renamed-target.image"
  run_pharo eval "Smalltalk at: #RenamedGlobal"
  assert_success
  assert_line "456"
}

@test "eval --rename without --save rejects existing targets and leaves no orphan changes file" {
  copy_image "test-rename-nosave.image"
  printf "precious-changes" > "$WORKDIR/already-there.changes"

  run_pharo eval --rename already-there "1 + 1"
  assert_failure
  assert_equal "$(cat "$WORKDIR/already-there.changes")" "precious-changes"

  run_pharo eval --rename transient-name "1 + 1"
  assert_success
  assert_output "2"
  refute_file_exists "$WORKDIR/transient-name.image"
  refute_file_exists "$WORKDIR/transient-name.changes"
}

@test "eval --rename cleans up unsaved changes file when evaluation fails and allows retry" {
  copy_image "test-rename-fail.image"

  run_pharo eval --rename retry-target "1 / 0"
  assert_failure
  refute_file_exists "$WORKDIR/retry-target.image"
  refute_file_exists "$WORKDIR/retry-target.changes"

  run_pharo eval --rename retry-target --save "1 := ."
  assert_failure
  refute_file_exists "$WORKDIR/retry-target.image"
  refute_file_exists "$WORKDIR/retry-target.changes"

  run_pharo eval --rename retry-target "Halt now"
  assert_failure
  refute_file_exists "$WORKDIR/retry-target.image"
  refute_file_exists "$WORKDIR/retry-target.changes"

  run_pharo eval --rename retry-target --save "[ Halt now ] on: Halt do: [ :h | h resume ]. 40 + 2"
  assert_success
  assert_file_exists "$WORKDIR/retry-target.image"
  assert_file_exists "$WORKDIR/retry-target.changes"
}

@test "eval --rename --save preserves original image when a Warning is signaled" {
  copy_image "test-rename-warn.image"
  local orig_image="$IMAGE"
  local orig_changes="${IMAGE%.image}.changes"
  local orig_img_cksum
  local orig_chg_cksum
  orig_img_cksum="$(cksum "$orig_image")"
  orig_chg_cksum="$(cksum "$orig_changes")"

  run_pharo eval --rename warn-fresh --save "Object compile: 'batch1EvalWarnProbe ^ 789'. Warning signal: 'harmless'. Smalltalk at: #EvalWarnGlobal put: Object new batch1EvalWarnProbe."
  assert_success
  assert_file_exists "$WORKDIR/warn-fresh.image"
  assert_file_exists "$WORKDIR/warn-fresh.changes"
  assert_equal "$(cksum "$orig_image")" "$orig_img_cksum"
  assert_equal "$(cksum "$orig_changes")" "$orig_chg_cksum"

  IMAGE="$WORKDIR/warn-fresh.image"
  run_pharo eval "(Object >> #batch1EvalWarnProbe) sourceCode"
  assert_success
  assert_output --partial "batch1EvalWarnProbe ^ 789"
}
