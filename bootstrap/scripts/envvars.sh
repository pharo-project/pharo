#!/usr/bin/env bash
#
# Set up environment variables used by the various
# bootstrap stages
#
# Required Input environment variables:
#
# - BUILD_NUMBER
# - BOOTSTRAP_ARCH
#
# Optional input environment variables:
#
# - BOOTSTRAP_CACHE		# Working directory during building
# - BOOTSTRAP_REPOSITORY	# Location of the pharo git clone
# - BOOTSTRAP_VMTARGET		# Location of the target VM
#				  This can be set when a custom VM is to be 
#				  used during bootstrap.
# - BOOTSTRAP_CACHE_HIT		# 1 when bootstrap-cache.sh restored the output
#				  of 3-prepare.sh, so 2-download.sh skips what
#				  only 3-prepare.sh needs
# - BOOTSTRAP_FORCE		# 1 to make bootstrap-cache.sh always miss
#
if [ -z ${BUILD_NUMBER+x} ]
then
    echo "BUILD_NUMBER not specified, defaulting to 0"
    export BUILD_NUMBER=0
fi

if [ -z ${BOOTSTRAP_ARCH+x} ]
then
    echo "BOOTSTRAP_ARCH not specified, defaulting to 64"
    export BOOTSTRAP_ARCH=64
fi

if [ -z ${BOOTSTRAP_REPOSITORY+x} ]
then
  export BOOTSTRAP_REPOSITORY="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." ; pwd -P)"
fi

ROOT_DIR="$(pwd -P)/build"

if [ -z ${BOOTSTRAP_CACHE+x} ]
then
  BOOTSTRAP_CACHE=${ROOT_DIR}/bootstrap-cache
fi
export BOOTSTRAP_CACHE

# This is the place where we put files we need to download. i.e. 
if [ -z ${BOOTSTRAP_DOWNLOADS+x} ]
then
  BOOTSTRAP_DOWNLOADS=${ROOT_DIR}/bootstrap-downloads
fi
export BOOTSTRAP_DOWNLOADS

# This is the VM used to load the code, i.e. the target VM
if [ -z ${BOOTSTRAP_VMTARGET+x} ]
then
    VM="${BOOTSTRAP_DOWNLOADS}/vmtarget/pharo --headless"
else
    VM="${BOOTSTRAP_VMTARGET} --headless"
fi

#This is the VM to use during the bootstrap (initialization of the small image)
VM_BOOTSTRAP="${BOOTSTRAP_DOWNLOADS}/vmBootstrap/pharo --headless"


# Flags to run the image
IMAGE_FLAGS="--no-default-preferences"

# Bundled Unix VM libcrypto builds may embed a non-existent build-host OPENSSLDIR.
# Configure SSL_CERT_FILE from standard system CA bundle locations when unset.
if [ "$(uname -s 2>/dev/null || true)" != "Darwin" ] && [ -z "${SSL_CERT_FILE:-}" ] && [ -z "${SSL_CERT_DIR:-}" ]; then
  for _ca_bundle in \
    /etc/ssl/certs/ca-certificates.crt \
    /etc/pki/tls/certs/ca-bundle.crt \
    /etc/ssl/ca-bundle.pem \
    /etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem \
    /etc/ssl/cert.pem \
    /usr/local/share/certs/ca-root-nss.crt; do
    if [ -r "${_ca_bundle}" ]; then
      export SSL_CERT_FILE="${_ca_bundle}"
      break
    fi
  done
  unset _ca_bundle
fi

# Include pharo version 
. $(cd "$(dirname "${BASH_SOURCE[0]}")" ; pwd -P)/envversion.sh

