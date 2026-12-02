#!/bin/bash
#
# Bootstrap the new image
#
set -x
set -e

echo $(date -u) "Bootstrap: Beginning to build the new image"

SCRIPTS="$(cd "$(dirname "${BASH_SOURCE[0]}")" ; pwd -P)"
. ${SCRIPTS}/envvars.sh

set_version_variables

# A POSIX variable
OPTIND=1         # Reset in case getopts has been used previously in the shell.

function show_help {
  echo
  "Pharo Build Script
  ==================
  This script assumes the existence of a new uninitialized image. Then it proceeds to its initialization and loading metacello on its.
  * Step 1:
    - Initialize the image
    - output: core.image
  * Step 2:
    - Bootstrap Monticello local repositories
    - output: monticello_bootstrap.image and changes file
  * Step 3:
    - Load Monticello remote repositories
    - output: monticello.image and changes file
  * Step 4:
    - Load Metacello
    - output: metacello.image and changes file

  Script arguments
  ================
  -a
    Architecture of the image. Indicates wether the image will be a 32 bit or 64 bit artifact.
    Expected values: 32, 64
  -h -?
    Prints this help message
  "
  exit 0
}

# Initialize our own variables:
ARCH_DESCRIPTION=${BOOTSTRAP_ARCH}

# Use -gt 1 to consume two arguments per pass in the loop (e.g. each
# argument has a corresponding value to go with it).
# Use -gt 0 to consume one or more arguments per pass in the loop (e.g.
# some arguments don't have a corresponding value to go with it such
# as in the --default example).
# note: if this is set to -gt 0 the /etc/hosts part is not recognized ( may be a bug )
while getopts "h?a:d" opt; do
    case "${opt}" in
    a)
        if [[ "${OPTARG}" -ne "32"  &&  "${OPTARG}" -ne "64" ]]; then
          echo "Invalid Option ${OPTARG}: expected architecture values are 32 or 64";
          exit 1;
        fi
        ARCH_DESCRIPTION=${OPTARG};
        ;;
    d)
        DESCRIBE=1;
        ;;
    h|\?)
        show_help;
        exit 0;
        ;;
  esac
done

shift $((OPTIND-1))
[ "$1" = "--" ] && shift

if [ -z "${ARCH_DESCRIPTION}" ]; then
  echo "No architecture specified. Please set the BOOTSTRAP_ARCH environment variable or use the -a argument";
  exit 1;
fi


if [[ -z "${BOOTSTRAP_REPOSITORY}" ]]; then
  GIT_COMMIT_HASH=$(git show -s --format=%h)
else
  GIT_COMMIT_HASH=$(git -C ${BOOTSTRAP_REPOSITORY} show -s --format=%h)
fi

SUFFIX=${ARCH_DESCRIPTION}bit-${GIT_COMMIT_HASH}

if [[ ${DESCRIBE} -eq "1" ]]; then
  echo "${SUFFIX}"
  exit 0
fi

BOOTSTRAP_IMAGE_NAME=bootstrap
BOOTSTRAP_ARCHIVE_IMAGE_NAME=${PHARO_NAME_PREFIX}-bootstrap-${SUFFIX}
HERMES_ARCHIVE_NAME=${PHARO_NAME_PREFIX}-hermesPackages-${SUFFIX}
COMPILER_IMAGE_NAME=${PHARO_NAME_PREFIX}-compiler-${SUFFIX}
TRAITS_IMAGE_NAME=${PHARO_NAME_PREFIX}-traits-${SUFFIX}
MC_BOOTSTRAP_IMAGE_NAME=${PHARO_NAME_PREFIX}-monticello_bootstrap-${SUFFIX}
METACELLO_IMAGE_NAME=${PHARO_NAME_PREFIX}-metacello-${SUFFIX}

#Get inside the bootstrap-cache folder. Pharo interprets relatives as relatives to the image and not the 'working directory'
cd "${BOOTSTRAP_CACHE}"

# Initializing bootstrap image
echo $(date -u) "[Compiler] Initializing Bootstraped Image and fixing the code"
${VM} "${BOOTSTRAP_IMAGE_NAME}.image" # I have to run once the image so the next time it starts the CommandLineHandler.
${VM} "${BOOTSTRAP_IMAGE_NAME}.image" perform --save PharoBootstrapInitialization fixMethodsIn: protocolsKernel.txt # Fixing some things espell does not handel well
${VM} "${BOOTSTRAP_IMAGE_NAME}.image" perform --save PharoBootstrapInitialization fixExtensionMethods

# Archive bootstrap image and prepare compiler image
echo "Prepare Bootstrap files"
cp "${BOOTSTRAP_IMAGE_NAME}.image" "${BOOTSTRAP_ARCHIVE_IMAGE_NAME}.image"
zip "${BOOTSTRAP_ARCHIVE_IMAGE_NAME}.zip" "${BOOTSTRAP_ARCHIVE_IMAGE_NAME}.image"
cp "${BOOTSTRAP_IMAGE_NAME}.image" "${COMPILER_IMAGE_NAME}.image"

# Archive binary Hermes packages
zip "monticello-src-packages.zip" pharo-local/package-cache/*.mcz
zip "${HERMES_ARCHIVE_NAME}.zip" *.hermes hermesSUnitPackages.txt

echo $(date -u) "[Compiler] Adding more Kernel packages"
# Step 1: BasicHermesTool installs the loadHermes command (Hermes-Extensions) and what it needs (Clap),
# and System-Version (needs Clap-Core and System-Time), so the version is set before step 2.
# NumberParser and System-NumberPrinting: printing the version parses and prints its numbers.
# It fails on any undeclared variable, so these packages must only need the kernel and each other.
HERMES_FIRST_PACKAGES="Math-Operations-Extensions.hermes Clap-Core.hermes Clap-Commands-Pharo.hermes Hermes-Extensions.hermes NumberParser.hermes System-NumberPrinting.hermes System-Time.hermes System-Version.hermes"
${VM} "${COMPILER_IMAGE_NAME}.image" perform --save BasicHermesTool load: --as-array ${HERMES_FIRST_PACKAGES}

# Now that System-Version is loaded, we can initialize the version.
# Step 2 needs it: FilesSourcesManager class>>initialize reads SystemVersion current.
${VM} "${COMPILER_IMAGE_NAME}.image" perform  --save SystemVersion setMajor:minor:patch:suffix:build:commitHash: ${PHARO_MAJOR} ${PHARO_MINOR} ${PHARO_PATCH} ${PHARO_SUFFIX} ${BUILD_NUMBER} ${PHARO_COMMIT_HASH}

# The rest of the list, without the step 1 packages, split at FileSystem-Path:
# as before the single-step install, the file system loads after 01-init.st and 02-initUnicode.st,
# in an image launch of its own (FileLocator and DiskStore initialize against the running session).
HERMES_REST_PACKAGES=$(
  tr ' ' '\n' < hermesPackageList.txt |
  grep -v -x -F -f <(tr ' ' '\n' <<< "${HERMES_FIRST_PACKAGES}") |
  grep -v '^$'
)
HERMES_BEFORE_FILESYSTEM=$(sed '/^FileSystem-Path\.hermes$/,$d' <<< "${HERMES_REST_PACKAGES}" | tr '\n' ' ')
HERMES_FROM_FILESYSTEM=$(sed -n '/^FileSystem-Path\.hermes$/,$p' <<< "${HERMES_REST_PACKAGES}" | tr '\n' ' ')

# Step 2: the loadHermes command installs the compiler and what comes before the file system,
# tolerating undeclared variables that later packages of the list define.
${VM} "${COMPILER_IMAGE_NAME}.image" loadHermes --save --no-fail-on-undeclared ${HERMES_BEFORE_FILESYSTEM}

${VM} "${COMPILER_IMAGE_NAME}.image" st ${BOOTSTRAP_REPOSITORY}/bootstrap/scripts/4-build-scripts/01-init.st --no-source --save --quit
${VM} "${COMPILER_IMAGE_NAME}.image" st ${BOOTSTRAP_REPOSITORY}/bootstrap/scripts/4-build-scripts/02-initUnicode.st --no-source --save --quit "${BOOTSTRAP_REPOSITORY}/resources/unicode/"

# Step 3: the file system and everything after it
${VM} "${COMPILER_IMAGE_NAME}.image" loadHermes --save --no-fail-on-undeclared ${HERMES_FROM_FILESYSTEM}

# The metacello image continues from the compiler image, which now holds every Hermes package
${VM} "${COMPILER_IMAGE_NAME}.image" save ${METACELLO_IMAGE_NAME}
${VM} "${METACELLO_IMAGE_NAME}.image" st ${BOOTSTRAP_REPOSITORY}/bootstrap/scripts/4-build-scripts/03-bootstrapMonticello.st --save --quit

git clone https://github.com/pharo-vcs/tonel.git -b "Pharo${PHARO_MAJOR}" "${BOOTSTRAP_CACHE}/tonel"
${VM} "${METACELLO_IMAGE_NAME}.image" metacello install --signalErrorOnWarning "filetree://${BOOTSTRAP_CACHE}/tonel" Tonel --groups core

#We need the next line because we will reload Tonel from github and this could cause some trouble later
zip "${METACELLO_IMAGE_NAME}.zip" ${METACELLO_IMAGE_NAME}.*

#We alias metacello without version number to make it easier to write the test scripts
cp "${METACELLO_IMAGE_NAME}.image" "metacello.image"
cp "${METACELLO_IMAGE_NAME}.changes" "metacello.changes"
zip "metacello.zip" metacello.image metacello.changes