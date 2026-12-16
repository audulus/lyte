#!/bin/bash
# Install packages from apt.llvm.org's LLVM 19 repository on an Ubuntu CI
# runner, e.g. `ci/apt-install-llvm.sh clang-19`.
#
# The runner image ships extra apt sources (Microsoft's) that we don't use,
# and when one of them is down a strict `apt-get update` fails the job (a 403
# from packages.microsoft.com did). So the update of our own source is strict
# (if it fails, the install would otherwise fall back to Ubuntu's older LLVM 19
# packages), while a failure of any other source only warns.
set -euo pipefail

codename=$(lsb_release -cs)
wget -qO- https://apt.llvm.org/llvm-snapshot.gpg.key | sudo gpg --dearmor -o /etc/apt/trusted.gpg.d/llvm.gpg
echo "deb http://apt.llvm.org/${codename}/ llvm-toolchain-${codename}-19 main" | sudo tee /etc/apt/sources.list.d/llvm.list
sudo rm -f /etc/apt/sources.list.d/microsoft-prod.list /etc/apt/sources.list.d/microsoft-prod.sources

# Refresh only apt.llvm.org, and fail if it can't be reached.
sudo apt-get update \
    -o Dir::Etc::sourcelist=/etc/apt/sources.list.d/llvm.list \
    -o Dir::Etc::sourceparts=- \
    -o APT::Get::List-Cleanup=0
# Then everything else, tolerating sources we don't need.
sudo apt-get update || echo "::warning::apt-get update failed for some sources; continuing"

sudo apt-get install -y "$@"
