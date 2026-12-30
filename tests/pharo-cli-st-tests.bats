#!/usr/bin/env bats

load test_helper.bash

setup() {
  setup-workdir
}

teardown() {
  kill-process-or-process-group
  teardown-workdir
}

@test "st --help prints help" {
  run_pharo st --help
  assert_success
  assert_output --partial "Usage: st [--help] [--no-source] [--quit] [--save] [--rename <NAME>] [<FILE>]"
  assert_line --partial  "--help      Prints this documentation"
}

# @test "st without st file exits with error" {
#   run_pharo st --quit
#   assert_success
#   assert_line --index 0 "Usage: st [--help] [ --quit ] <FILE>"
#   assert_line --index 1 --partial "--help    list this help message"
# }

@test "st can load a valid st file and quit" {
  echo 'Transcript show: 3 + 5; newLine' > "$WORKDIR/test-code.st"
  run_pharo st "$WORKDIR/test-code.st" --quit
  assert_success
  assert_output "8"
}

@test "st outputs error if any when evaluating st file" {
  echo '1 / 0' > "$WORKDIR/test-code.st"
  run_pharo st "$WORKDIR/test-code.st" --quit
  assert_failure
  assert_line --index 0 --regexp "[[:blank:]]*ZeroDivide"
  assert_line --index 1 --regexp "[[:blank:]]*SmallInteger>>/"
}

@test "st outputs error if any when loading st file" {
  echo '1 := .' > "$WORKDIR/test-code.st"
  run_pharo st "$WORKDIR/test-code.st" --quit
  assert_failure
  assert_line --index 0 --regexp "[[:blank:]]*Syntax Error on line 1: 'End of statement expected'"
  assert_line --index 2 --regexp "[[:blank:]]*1: 1 := ."
  assert_line --index 3 --partial "_^_"
}

@test "st without --quit keeps the image alive" {
  echo '42' > "$WORKDIR/long-running.st"
  run_pharo_in_backgroud  st "$WORKDIR/long-running.st"
  # Give it a moment to start
  sleep 2

  assert_is_running $pid
}

@test "st does not save if flag --save absent" {
  copy_image "test-save.image"
  echo "Smalltalk at: #CommandLineHandler put: 123." > "$WORKDIR/define-global.st"
  run_pharo st --quit "$WORKDIR/define-global.st"
  assert_success

  echo "Transcript show: (Smalltalk at: #CommandLineHandler) printString; newLine." > "$WORKDIR/check-global.st"
  run_pharo st --quit "$WORKDIR/check-global.st"
  assert_success
  refute_line "123"
}

@test "st --save preserves changes in the image" {
  copy_image "test-save.image"
  echo "Smalltalk at: #MyGlobal put: 123." > "$WORKDIR/define-global.st"
  run_pharo st --quit --save "$WORKDIR/define-global.st"
  assert_success

  # Check that the evaluation of the previous script has been persisted
  echo "Transcript show: (Smalltalk at: #MyGlobal) printString; newLine." > "$WORKDIR/check-global.st"
  run_pharo st "$WORKDIR/check-global.st" --quit
  assert_success
  assert_line "123"
}

@test "st --rename cleans up unsaved changes file when script fails even without --quit" {
  copy_image "test-st-rename.image"
  echo '1 / 0' > "$WORKDIR/bad.st"
  echo '40 + 2' > "$WORKDIR/good.st"

  run_pharo st --rename retry-st "$WORKDIR/bad.st"
  assert_failure
  refute_file_exists "$WORKDIR/retry-st.image"
  refute_file_exists "$WORKDIR/retry-st.changes"

  run_pharo st --quit --rename retry-st --save "$WORKDIR/bad.st"
  assert_failure
  refute_file_exists "$WORKDIR/retry-st.image"
  refute_file_exists "$WORKDIR/retry-st.changes"

  run_pharo st --quit --rename retry-st --save "$WORKDIR/good.st"
  assert_success
  assert_file_exists "$WORKDIR/retry-st.image"
  assert_file_exists "$WORKDIR/retry-st.changes"
}

@test "st --rename --save preserves original image when script signals a Warning" {
  copy_image "test-st-rename-warn.image"
  local orig_image="$IMAGE"
  local orig_changes="${IMAGE%.image}.changes"
  local orig_img_cksum
  local orig_chg_cksum
  orig_img_cksum="$(cksum "$orig_image")"
  orig_chg_cksum="$(cksum "$orig_changes")"

  cat > "$WORKDIR/warn-save.st" <<'EOF'
Object compile: 'batch1StWarnProbe ^ 321'.
Warning signal: 'harmless'.
Smalltalk at: #StWarnGlobal put: Object new batch1StWarnProbe.
EOF

  run_pharo st --quit --save --rename st-warn-fresh "$WORKDIR/warn-save.st"
  assert_success
  assert_file_exists "$WORKDIR/st-warn-fresh.image"
  assert_file_exists "$WORKDIR/st-warn-fresh.changes"
  assert_equal "$(cksum "$orig_image")" "$orig_img_cksum"
  assert_equal "$(cksum "$orig_changes")" "$orig_chg_cksum"

  IMAGE="$WORKDIR/st-warn-fresh.image"
  run_pharo eval "(Object >> #batch1StWarnProbe) sourceCode"
  assert_success
  assert_output --partial "batch1StWarnProbe ^ 321"
}
