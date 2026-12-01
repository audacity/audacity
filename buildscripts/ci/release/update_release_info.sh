#!/usr/bin/env bash
# Publish a GitHub release to the in-app updater feed, with the framework's
# release scripts. Run by au4_update_release_info.yml from the repository root.
#
# Environment:
#   MODE               stable, or testing for the test channel
#   TAG                release tag; the latest stable release when empty
#   GH_TOKEN           GitHub token that can read the release
#   GITHUB_REPOSITORY  owner/repo of the release
#   S3_KEY, S3_SECRET  credentials of the feed's bucket
#   UPDATE_FEED_LATEST_RELEASE, UPDATE_FEED_ALL_RELEASE,
#   UPDATE_FEED_LATEST_TESTING, UPDATE_FEED_ALL_TESTING
#                      s3:// URLs of the feed files: the release offered to the
#                      updater and the notes of the previous releases, per mode
set -euo pipefail

MODE="${MODE:-}"
TAG="${TAG:-}"

case "${MODE}" in
  stable|testing) ;;
  *) echo "::error ::Mode must be stable or testing, not '${MODE}'"; exit 1 ;;
esac

# The feed files of the mode
if [[ "${MODE}" == 'testing' ]]; then
  latest="${UPDATE_FEED_LATEST_TESTING:?set the organisation variable}"
  all="${UPDATE_FEED_ALL_TESTING:?set the organisation variable}"
else
  latest="${UPDATE_FEED_LATEST_RELEASE:?set the organisation variable}"
  all="${UPDATE_FEED_ALL_RELEASE:?set the organisation variable}"
fi

if [[ -n "${TAG}" ]]; then
  # A draft is not visible to a read-only token, so "not found" means draft or wrong tag.
  if ! info="$(gh release view "${TAG}" --json isDraft,isPrerelease,body --jq '"\(.isDraft) \(.isPrerelease) \(.body|length)"' 2>&1)"; then
    echo "::error ::No published release ${TAG} (${info}): publish the draft release first"
    exit 1
  fi
  read -r draft prerelease body_length <<<"${info}"
  if [[ "${draft}" == 'true' ]]; then
    echo "::error ::${TAG} is a draft: publish the release first"
    exit 1
  fi
  if [[ "${prerelease}" == 'true' && "${MODE}" == 'stable' ]]; then
    echo "::error ::${TAG} is a pre-release, it cannot go to the stable feed"
    exit 1
  fi
  if (( body_length == 0 )); then
    echo "::error ::${TAG} has no release notes: the update dialog shows them, write them first"
    exit 1
  fi
fi

echo "::group::Make the release info file"
bash muse/buildscripts/ci/release/make_release_info_file.sh \
  --token "${GH_TOKEN}" \
  --repo "${GITHUB_REPOSITORY}" \
  --release_tag "${TAG}"
echo "::endgroup::"

# Name the version as the updater reads it: v4.0.2, or v4.1.0-beta.2 for the tag Audacity-4.1.0-beta-2
file=build.artifacts/release_info.json
tag="$(jq -r '.tag_name' "${file}")"
version="v${tag#Audacity-}"
version="$(sed -E 's/-(alpha|beta|rc)-([0-9]+)$/-\1.\2/' <<<"${version}")"
jq --arg version "${version}" '.tag_name = $version' "${file}" > "${file}.tmp"
mv "${file}.tmp" "${file}"
echo "${tag} -> ${version}"

# The updater takes the first asset of its platform's file type.
# Currently it only checks the architecture on Linux, it doesn't check on macOS and Windows (audacity/audacity#12679).
# GitHub lists the assets by name, ARM first.
# Until the updater is architecture-aware everywhere, put first the package that runs on every machine of the platform.
jq '.assets |= sort_by([
      (if (.name | endswith(".dmg")) then                   # macOS: universal runs on both
         (if (.name | test("-universal\\.")) then 0 else 1 end)
       elif (.name | endswith(".msi")) then                 # Windows: x86_64 runs on ARM too, not the reverse
         (if (.name | test("-x86_64\\.")) then 0 else 1 end)
       else 1 end),                                         # Linux: the updater already checks the architecture
      .name])' "${file}" > "${file}.tmp"
mv "${file}.tmp" "${file}"
echo "assets: $(jq -r '[.assets[].name] | join(" ")' "${file}")"

echo "::group::Push the release info to S3"
# The bucket rejects ACLs (public read comes from its policy); --s3_bucket is the S3 host
s3_args=(--s3_key "${S3_KEY}" --s3_secret "${S3_SECRET}" --s3_bucket s3.amazonaws.com)
push=(bash muse/buildscripts/ci/release/push_file_to_s3.sh --no_acl_public "${s3_args[@]}")

"${push[@]}" --s3_url "${latest}" --file_name release_info.json

# The notes of the previous releases: seed the file on the first run. s3cmd ls lists
# nothing for a missing key; any other outcome than an empty list must not overwrite it.
if ! existing="$(s3cmd ls "${all}")"; then
  echo "::error ::s3cmd ls ${all} failed"
  exit 1
fi
if [[ -z "${existing}" ]]; then
  echo '{"releases": []}' > build.artifacts/previous_releases_notes.json
  "${push[@]}" --s3_url "${all}" --file_name previous_releases_notes.json
fi

bash muse/buildscripts/ci/release/make_previous_releases_notes.sh "${s3_args[@]}" \
  --s3_url "${all}" \
  --current_file_name release_info.json \
  --previous_file_name previous_releases_notes.json

"${push[@]}" --s3_url "${all}" --file_name previous_releases_notes.json
echo "::endgroup::"
