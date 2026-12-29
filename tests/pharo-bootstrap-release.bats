#!/usr/bin/env bats

load test_helper.bash

setup() {
  setup-workdir
  REPO_ROOT="$(cd "$ROOT_DIR/.." && pwd)"
}

teardown() {
  kill-process-or-process-group
  teardown-workdir
}

@test "5-installIDE.sh, 4-installMetacello.sh, and testStrictInstall.sh print help cleanly even outside git" {
  [ -x "$REPO_ROOT/bootstrap/scripts/5-installIDE.sh" ]
  [ -x "$REPO_ROOT/bootstrap/scripts/4-installMetacello.sh" ]
  [ -x "$REPO_ROOT/bootstrap/scripts/testStrictInstall.sh" ]

  local gitless_dir
  gitless_dir="$(mktemp -d)"
  mkdir -p "$gitless_dir/bootstrap"
  cp -a "$REPO_ROOT/bootstrap/scripts" "$gitless_dir/bootstrap/"

  BOOTSTRAP_REPOSITORY="$gitless_dir" run bash -c "cd '$gitless_dir' && '$gitless_dir/bootstrap/scripts/5-installIDE.sh' -h"
  [ "$status" -eq 0 ] || { rm -rf "$gitless_dir"; false; }
  assert_output --partial "Pharo Build Script"

  BOOTSTRAP_REPOSITORY="$gitless_dir" run bash -c "cd '$gitless_dir' && '$gitless_dir/bootstrap/scripts/4-installMetacello.sh' -h"
  [ "$status" -eq 0 ] || { rm -rf "$gitless_dir"; false; }
  assert_output --partial "Pharo Build Script"

  BOOTSTRAP_REPOSITORY="$gitless_dir" run bash -c "cd '$gitless_dir' && '$gitless_dir/bootstrap/scripts/testStrictInstall.sh'"
  local strict_status="$status"
  rm -rf "$gitless_dir"
  [ "$strict_status" -eq 0 ]
  assert_output --partial "testStrictInstall.sh Clap"
}

@test "envversion.sh computes clean PHARO_NAME_PREFIX and PHARO_SUFFIX across release, rc, snapshot, and PR builds" {
  local git_dir="$WORKDIR/mock-repo"
  mkdir -p "$git_dir"
  git -C "$git_dir" init -q
  git -C "$git_dir" config user.email "test@pharo.org"
  git -C "$git_dir" config user.name "Pharo Test"
  git -C "$git_dir" checkout -q -b Pharo15
  echo "init" > "$git_dir/README"
  git -C "$git_dir" add README
  git -C "$git_dir" commit -q -m "Initial commit"
  git -C "$git_dir" tag v15.0.0

  # 1. Exact release tag v15.0.0 -> empty PHARO_SUFFIX and NO trailing hyphen in PHARO_NAME_PREFIX
  run bash -c "source '$REPO_ROOT/bootstrap/scripts/envversion.sh'; BOOTSTRAP_REPOSITORY='$git_dir' BRANCH_NAME='Pharo15' set_version_variables; printf '%s|%s|%s|%s|%s' \"\$PHARO_MAJOR\" \"\$PHARO_MINOR\" \"\$PHARO_PATCH\" \"\$PHARO_SUFFIX\" \"\$PHARO_NAME_PREFIX\""
  assert_success
  assert_output "15|0|0||Pharo15.0"

  # 2. Pre-release tag v15.0.1-rc.1 (dot-separated SemVer pre-release) -> PHARO_SUFFIX=rc.1 and PHARO_NAME_PREFIX=Pharo15.0-rc.1
  echo "rc" >> "$git_dir/README"
  git -C "$git_dir" commit -q -am "RC commit"
  git -C "$git_dir" tag v15.0.1-rc.1
  run bash -c "source '$REPO_ROOT/bootstrap/scripts/envversion.sh'; BOOTSTRAP_REPOSITORY='$git_dir' BRANCH_NAME='Pharo15' set_version_variables; printf '%s|%s|%s|%s|%s' \"\$PHARO_MAJOR\" \"\$PHARO_MINOR\" \"\$PHARO_PATCH\" \"\$PHARO_SUFFIX\" \"\$PHARO_NAME_PREFIX\""
  assert_success
  assert_output "15|0|1|rc.1|Pharo15.0-rc.1"

  # 2b. Promoting that exact RC commit to final v15.0.1 -> prefers final tag over pre-release tag on HEAD
  git -C "$git_dir" tag v15.0.1
  run bash -c "source '$REPO_ROOT/bootstrap/scripts/envversion.sh'; BOOTSTRAP_REPOSITORY='$git_dir' BRANCH_NAME='Pharo15' set_version_variables; printf '%s|%s|%s|%s|%s' \"\$PHARO_MAJOR\" \"\$PHARO_MINOR\" \"\$PHARO_PATCH\" \"\$PHARO_SUFFIX\" \"\$PHARO_NAME_PREFIX\""
  assert_success
  assert_output "15|0|1||Pharo15.0"

  # 3. Untagged development commit on Pharo15 -> SNAPSHOT
  echo "snap" >> "$git_dir/README"
  git -C "$git_dir" commit -q -am "Snapshot commit"
  run bash -c "source '$REPO_ROOT/bootstrap/scripts/envversion.sh'; BOOTSTRAP_REPOSITORY='$git_dir' BRANCH_NAME='Pharo15' set_version_variables; printf '%s|%s' \"\$PHARO_SUFFIX\" \"\$PHARO_NAME_PREFIX\""
  assert_success
  assert_output "SNAPSHOT|Pharo15.0-SNAPSHOT"

  # 4. PR branch -> PR
  run bash -c "source '$REPO_ROOT/bootstrap/scripts/envversion.sh'; BOOTSTRAP_REPOSITORY='$git_dir' BRANCH_NAME='fix-issue-123' set_version_variables; printf '%s|%s' \"\$PHARO_SUFFIX\" \"\$PHARO_NAME_PREFIX\""
  assert_success
  assert_output "PR|Pharo15.0-PR"
}

@test "4-installMetacello.sh preserves empty PHARO_SUFFIX argument on vX.Y.Z tagged release builds" {
  local git_dir="$WORKDIR/release-repo"
  local cache_dir="$WORKDIR/bootstrap-cache"
  mkdir -p "$git_dir" "$cache_dir/pharo-local/package-cache"
  git -C "$git_dir" init -q
  git -C "$git_dir" config user.email "test@pharo.org"
  git -C "$git_dir" config user.name "Pharo Test"
  git -C "$git_dir" checkout -q -b Pharo15
  echo "release" > "$git_dir/README"
  git -C "$git_dir" add README
  git -C "$git_dir" commit -q -m "Release commit"
  git -C "$git_dir" tag v15.0.0
  local expected_sha
  expected_sha="$(git -C "$git_dir" rev-parse --verify HEAD)"

  touch "$cache_dir/bootstrap.image" \
        "$cache_dir/pharo-local/package-cache/dummy.mcz" \
        "$cache_dir/Kernel.hermes" \
        "$cache_dir/hermesSUnitPackages.txt" \
        "$cache_dir/hermesPackageList.txt"

  mkdir -p "$WORKDIR/mock-bin"
  cat > "$WORKDIR/mock-bin/zip" << 'EOF'
#!/usr/bin/env bash
touch "$1"
EOF
  chmod +x "$WORKDIR/mock-bin/zip"

  cat > "$WORKDIR/mock-vm.sh" << 'EOF'
#!/usr/bin/env bash
for arg in "$@"; do
  if [[ "$arg" == "setMajor:minor:patch:suffix:build:commitHash:" ]]; then
    printf "ARGC=%d\n" "$#" > "$MOCK_VM_LOG"
    idx=0
    for a in "$@"; do
      printf "ARG[%d]=<%s>\n" "$idx" "$a" >> "$MOCK_VM_LOG"
      idx=$((idx + 1))
    done
    exit 99
  fi
done
exit 0
EOF
  chmod +x "$WORKDIR/mock-vm.sh"

  set +e
  PATH="$WORKDIR/mock-bin:$PATH" \
  MOCK_VM_LOG="$WORKDIR/vm-args.log" \
  BOOTSTRAP_REPOSITORY="$git_dir" \
  BOOTSTRAP_CACHE="$cache_dir" \
  BOOTSTRAP_ARCH=64 \
  BRANCH_NAME=Pharo15 \
  BUILD_NUMBER=42 \
  BOOTSTRAP_VMTARGET="$WORKDIR/mock-vm.sh" \
    "$REPO_ROOT/bootstrap/scripts/4-installMetacello.sh" >/dev/null 2>&1
  local rc=$?
  set -e

  [ "$rc" -eq 99 ]
  assert_file_exists "$WORKDIR/vm-args.log"
  run cat "$WORKDIR/vm-args.log"
  assert_line "ARGC=12"
  assert_line "ARG[0]=<--headless>"
  assert_line --partial "ARG[1]=<Pharo15.0-compiler-64bit-"
  assert_line "ARG[4]=<SystemVersion>"
  assert_line "ARG[5]=<setMajor:minor:patch:suffix:build:commitHash:>"
  assert_line "ARG[6]=<15>"
  assert_line "ARG[7]=<0>"
  assert_line "ARG[8]=<0>"
  assert_line "ARG[9]=<>"
  assert_line "ARG[10]=<42>"
  assert_line "ARG[11]=<${expected_sha}>"

  # Also verify that real Pharo perform accepts those exact 6 arguments with empty suffix
  run_pharo --no-default-preferences perform SystemVersion setMajor:minor:patch:suffix:build:commitHash: "15" "0" "0" "" "42" "${expected_sha}"
  assert_success
}

@test "prepare_for_upload.sh packages both release (Pharo15.0) and snapshot (Pharo15.0-SNAPSHOT) artifacts cleanly" {
  local git_dir="$WORKDIR/upload-repo"
  mkdir -p "$git_dir/artifacts"
  git -C "$git_dir" init -q
  git -C "$git_dir" config user.email "test@pharo.org"
  git -C "$git_dir" config user.name "Pharo Test"
  git -C "$git_dir" checkout -q -b Pharo15
  echo "release" > "$git_dir/README"
  git -C "$git_dir" add README
  git -C "$git_dir" commit -q -m "Release commit"
  git -C "$git_dir" tag v15.0.0

  touch "$git_dir/artifacts/Pharo15.0-64bit-abc1234.zip" \
        "$git_dir/artifacts/Pharo15.0-metacello-64bit-abc1234.zip" \
        "$git_dir/artifacts/Pharo15.0-bootstrap-64bit-abc1234.zip"

  run bash -c "cd '$git_dir/artifacts' && BUILD_NUMBER=42 '$REPO_ROOT/bootstrap/scripts/prepare_for_upload.sh' 64"
  assert_success
  assert_file_exists "$git_dir/artifacts/latest-64.zip"
  assert_file_exists "$git_dir/artifacts/latest-minimal-64.zip"
  assert_file_exists "$git_dir/artifacts/stable-64.zip"
  assert_file_exists "$git_dir/artifacts/Pharo15.0.build.42.sha.abc1234.arch.64bit.zip"
  assert_file_exists "$git_dir/artifacts/Pharo15.0-metacello.build.42.sha.abc1234.arch.64bit.zip"
  assert_file_exists "$git_dir/artifacts/Pharo15.0-bootstrap.build.42.sha.abc1234.arch.64bit.zip"

  # Also verify snapshot build packaging (Pharo15.0-SNAPSHOT)
  echo "next" >> "$git_dir/README"
  git -C "$git_dir" commit -q -am "Snapshot commit"
  mkdir -p "$git_dir/snap-artifacts"
  touch "$git_dir/snap-artifacts/Pharo15.0-SNAPSHOT-64bit-def5678.zip" \
        "$git_dir/snap-artifacts/Pharo15.0-SNAPSHOT-metacello-64bit-def5678.zip" \
        "$git_dir/snap-artifacts/Pharo15.0-SNAPSHOT-bootstrap-64bit-def5678.zip"

  run bash -c "cd '$git_dir/snap-artifacts' && BUILD_NUMBER=43 '$REPO_ROOT/bootstrap/scripts/prepare_for_upload.sh' 64"
  assert_success
  assert_file_exists "$git_dir/snap-artifacts/latest-64.zip"
  assert_file_exists "$git_dir/snap-artifacts/latest-minimal-64.zip"
  refute_file_exists "$git_dir/snap-artifacts/stable-64.zip"
  assert_file_exists "$git_dir/snap-artifacts/Pharo15.0-SNAPSHOT.build.43.sha.def5678.arch.64bit.zip"
  assert_file_exists "$git_dir/snap-artifacts/Pharo15.0-SNAPSHOT-metacello.build.43.sha.def5678.arch.64bit.zip"
  assert_file_exists "$git_dir/snap-artifacts/Pharo15.0-SNAPSHOT-bootstrap.build.43.sha.def5678.arch.64bit.zip"

  # Missing bootstrap archive must fail fast with non-zero exit
  mkdir -p "$git_dir/empty-artifacts"
  run bash -c "cd '$git_dir/empty-artifacts' && '$REPO_ROOT/bootstrap/scripts/prepare_for_upload.sh' 64"
  assert_failure
}

@test "runTests.sh and runPharoCommandLineTests.sh resolve tagged release Pharo15.0-64bit archives cleanly" {
  local stage_dir="$WORKDIR/test-stage"
  local cache_dir="$stage_dir/bootstrap-cache"
  mkdir -p "$cache_dir" "$stage_dir/bootstrap/scripts" "$stage_dir/tests" "$stage_dir/mock-bin"
  cp -a "$REPO_ROOT/bootstrap/scripts/." "$stage_dir/bootstrap/scripts/"

  # Stub getPharoVM.sh, unzip, pharo, and run-cli-tests.sh so we verify exact archive & VM version resolution without network
  cat > "$stage_dir/bootstrap/scripts/getPharoVM.sh" << 'EOF'
#!/usr/bin/env bash
printf "VM_VERSION=%s\n" "$1" > "$MOCK_LOG"
EOF
  chmod +x "$stage_dir/bootstrap/scripts/getPharoVM.sh"

  cat > "$stage_dir/mock-bin/unzip" << 'EOF'
#!/usr/bin/env bash
printf "UNZIP=%s\n" "$(basename "$1")" >> "$MOCK_LOG"
base="$(basename "$1" .zip)"
touch "${base}.image" "${base}.changes"
EOF
  chmod +x "$stage_dir/mock-bin/unzip"

  cat > "$stage_dir/pharo" << 'EOF'
#!/usr/bin/env bash
printf "PHARO_RAN=%s\n" "$1" >> "$MOCK_LOG"
EOF
  chmod +x "$stage_dir/pharo"

  cat > "$stage_dir/tests/run-cli-tests.sh" << 'EOF'
#!/usr/bin/env bash
printf "CLI_TESTS_RAN=1\n" >> "$MOCK_LOG"
EOF
  chmod +x "$stage_dir/tests/run-cli-tests.sh"

  touch "$cache_dir/Pharo15.0-64bit-abc1234.sources" \
        "$cache_dir/Pharo15.0-64bit-abc1234.zip" \
        "$cache_dir/Pharo15.0-bootstrap-64bit-abc1234.zip" \
        "$cache_dir/Pharo15.0-metacello-64bit-abc1234.zip"

  run bash -c "cd '$stage_dir' && PATH='$stage_dir/mock-bin':\"\$PATH\" MOCK_LOG='$stage_dir/run1.log' BOOTSTRAP_REPOSITORY='$stage_dir' BOOTSTRAP_CACHE='$cache_dir' '$stage_dir/bootstrap/scripts/runTests.sh' 64 Tests-linux-64"
  assert_success
  run cat "$stage_dir/run1.log"
  assert_line "VM_VERSION=150"
  assert_line "UNZIP=Pharo15.0-64bit-abc1234.zip"
  assert_line "PHARO_RAN=Pharo.image"

  rm -f "$stage_dir"/Pharo*
  run bash -c "cd '$stage_dir' && PATH='$stage_dir/mock-bin':\"\$PATH\" MOCK_LOG='$stage_dir/run2.log' BOOTSTRAP_REPOSITORY='$stage_dir' BOOTSTRAP_CACHE='$cache_dir' '$stage_dir/bootstrap/scripts/runPharoCommandLineTests.sh'"
  assert_success
  run cat "$stage_dir/run2.log"
  assert_line "VM_VERSION=150"
  assert_line "UNZIP=Pharo15.0-64bit-abc1234.zip"
  assert_line "CLI_TESTS_RAN=1"
}
