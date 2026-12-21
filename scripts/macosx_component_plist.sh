#!/bin/sh
# Create the pkgbuild component property list for the macOS .pkg.
#
# Usage: macosx_component_plist.sh root plist
#
# By default pkgbuild marks every bundle as relocatable and version
# checked.  This breaks the installer in two ways:
#
#   - Relocatable: Installer asks Launch Services for an existing copy
#     of org.swi-prolog.swipl-win and installs the app *there*, e.g.,
#     into the cmake install staging tree or a build directory,
#     rather than into /Applications.
#   - Version checked: Installer silently skips a bundle if the
#     installed copy has a higher version, so installing a stable
#     release over a development version leaves the old framework.
#
# Both are wrong for us: the user runs this installer to get exactly
# this version in /Applications and /Library/Frameworks.

set -e

root="$1"
plist="$2"

/usr/bin/pkgbuild --analyze --root "$root" "$plist"

i=0
while /usr/bin/plutil -extract $i xml1 -o /dev/null "$plist" >/dev/null 2>&1; do
  /usr/bin/plutil -replace $i.BundleIsRelocatable   -bool NO "$plist"
  /usr/bin/plutil -replace $i.BundleIsVersionChecked -bool NO "$plist"
  i=$((i+1))
done

if [ $i = 0 ]; then
  echo "ERROR: no bundles found in $root" >&2
  exit 1
fi

echo "Component plist: $i bundle(s) made non-relocatable"
