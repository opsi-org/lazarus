#!/bin/sh
# Reads the binary version from the Lazarus project file (.lpi, xml) and
# writes it to version.env (dotenv artifact: BINARY_VERSION).
# For opsi-script release tags it also checks that the version matches the
# tag, the plists and the changelog.
#
# Expects the variables PROJECT_REPOSITORY_PATH and PROJECT_NAME.
# Optional: CI_COMMIT_TAG.
# Uses only POSIX sh, grep and sed (runs in the opsi-builder image).

set -eu

: "${PROJECT_REPOSITORY_PATH:?PROJECT_REPOSITORY_PATH is not set}"
: "${PROJECT_NAME:?PROJECT_NAME is not set}"

LAZ_PROJECT_FILE="${PROJECT_REPOSITORY_PATH}/${PROJECT_NAME}.lpi"

# Value of the first <$1 Value="..."/> element, 0 if it is missing.
lpi_value() {
	value=$(grep -o "<$1 Value=\"[0-9]*\"" "$LAZ_PROJECT_FILE" | head -n 1 | sed 's/.*"\([0-9]*\)"/\1/' || true)
	echo "${value:-0}"
}

MajorVersionNr=$(lpi_value MajorVersionNr)
MinorVersionNr=$(lpi_value MinorVersionNr)
RevisionNr=$(lpi_value RevisionNr)
BuildNr=$(lpi_value BuildNr)
BINARY_VERSION="${MajorVersionNr}.${MinorVersionNr}.${RevisionNr}.${BuildNr}"
echo "$BINARY_VERSION"

# Fail early if the version in the sources does not match the tag
if [ "${PROJECT_NAME}" = "opsiscript" ]; then
	TagVersion=$(printf '%s\n' "${CI_COMMIT_TAG:-}" | sed -n 's/^opsi-script_\([0-9]\{1,\}\(\.[0-9]\{1,\}\)\{3\}\)$/\1/p')
	if [ -n "$TagVersion" ]; then
		errors=""
		add_error() {
			errors="${errors}${1}
"
		}

		if [ "$TagVersion" != "$BINARY_VERSION" ]; then
			add_error "Version in ${LAZ_PROJECT_FILE} ($BINARY_VERSION) does not match tag version ($TagVersion)"
		fi

		for plist in info-os.plist info-osgui.plist; do
			PlistVersion=$(tr -d '\r' <"${PROJECT_REPOSITORY_PATH}/${plist}" |
				sed -n '/<key>CFBundleShortVersionString<\/key>/{n;s/.*<string>\([^<]*\)<\/string>.*/\1/p;q;}')
			if [ "$PlistVersion" != "$TagVersion" ]; then
				add_error "CFBundleShortVersionString in ${plist} ($PlistVersion) does not match tag version ($TagVersion)"
			fi
		done

		ChangelogVersion=$(sed -n 's/^## \[\([0-9]\{1,\}\(\.[0-9]\{1,\}\)\{3\}\)\].*/\1/p' "${PROJECT_REPOSITORY_PATH}/CHANGELOG.md" | head -n 1)
		if [ "$ChangelogVersion" != "$TagVersion" ]; then
			add_error "Latest CHANGELOG.md entry ($ChangelogVersion) does not match tag version ($TagVersion)"
		fi

		if [ -n "$errors" ]; then
			printf '%s' "$errors" >&2
			exit 1
		fi
	fi
fi

echo "BINARY_VERSION=${BINARY_VERSION}" >version.env
