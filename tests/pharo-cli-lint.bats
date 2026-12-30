#!/usr/bin/env bats

load test_helper.bash

# Renraku-CLI-Tests defines the rule ReLintRunnerTestRule.
# It reports the two methods of the package sending lintRunnerTestViolation.

setup() {
  setup-workdir
}

teardown() {
  teardown-workdir
}

@test "lint --help prints help" {
  run_pharo lint --help
  assert_success
  assert_output --partial "Usage: lint [--help] [--rules-from <rules-from-value>] [--fail-on-critique] [--rename <NAME>] [<PACKAGE>]"
}

@test "lint prints where each critique is" {
  run_pharo_with_timeout 10 lint Renraku-CLI-Tests --rules-from Renraku-CLI-Tests
  assert_success
  assert_line "Renraku-CLI-Tests ReLintRunnerFixture>>#violation:3: Sends lintRunnerTestViolation"
  assert_line "Renraku-CLI-Tests Object>>#lintRunnerFixtureExtension:3: Sends lintRunnerTestViolation"
  assert_line "2 critiques."
}

@test "lint fails on a critique with flag --fail-on-critique" {
  run_pharo_with_timeout 10 lint --fail-on-critique Renraku-CLI-Tests --rules-from Renraku-CLI-Tests
  assert_failure
  assert_line "2 critiques."
}

@test "lint does not fail without critiques with flag --fail-on-critique" {
  run_pharo_with_timeout 10 lint --fail-on-critique Renraku-CLI --rules-from Renraku-CLI-Tests
  assert_success
  assert_line "0 critiques."
}
