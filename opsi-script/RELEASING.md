# How to release opsi-script

A release of opsi-script has these stages:

1. Describe the changes in the changelog while you work (section `Unreleased`).
2. Set the new version in the sources, move the `Unreleased` changes to the new version and commit.
3. Tag the commit. The tag starts the CI/CD pipeline, which builds, signs and uploads the binaries to the binaryindex.
4. Build the opsi-script package from the uploaded binaries.

All paths in this file are relative to the root of the repository `uib/lazarus`.

## 1. Describe the changes in the changelog

Add every change that is relevant for users to the section `## [Unreleased]` at the top of `opsi-script/CHANGELOG.md`, ideally together with the change itself. Create the section if it does not exist.

- Group the entries under `### Added`, `### Changed`, `### Fixed` or `### Removed`.
- End each entry with the name of the person who made the change.
- Describe only changes that are relevant for users.
- Before a release, check that nothing is missing, for example with the commits marked `pub` since the last release: `git log --oneline opsi-script_<last version>..HEAD`.

## 2. Set the new version

Set the version `<major>.<minor>.<revision>.<build>` (for example `4.12.23.3`) in all of these files:

- `opsi-script/opsiscript.lpi`: `MajorVersionNr`, `MinorVersionNr`, `RevisionNr` and `BuildNr` in `<VersionInfo>`.
- `opsi-script/info-os.plist` and `opsi-script/info-osgui.plist`: `CFBundleShortVersionString` (important for macOS code signing). Leave `CFBundleVersion` unchanged.
- `opsi-script/CHANGELOG.md`: rename the heading `## [Unreleased]` to `## [<version>] - <YYYY-MM-DD>`. The next change creates a new `Unreleased` section.

## 3. Commit and tag

1. Commit the changes, for example `[chg] Set version to 4.12.23.3`. The format of commit messages is defined in `opsi-spec` (`development/git-commits.md`).

2. Create the tag `opsi-script_<version>` on this commit, for example `git tag opsi-script_4.12.23.3`. The tag name must be `opsi-script_` followed by exactly four numbers separated by dots. Otherwise the pipeline does not check the version.

3. Push the commit. Do not push the tag until the version commit is on the remote branch.

The job `init:version` fails early if the version in the latest changelog entry (`## [<version>]`, the section `Unreleased` is ignored), in `opsiscript.lpi` or in one of the two plist files does not match the tag. In that case fix the files, move the tag (`git tag -f opsi-script_<version>`) and push it again (`git push --force origin opsi-script_<version>`).

## 4. Check the GitLab runners

In GitLab go to `uib/lazarus` -> `Settings` -> `CI/CD` -> `Runners` and check that all runners for compiling opsi-script are online. The jobs select the runner by tag:

| Tags | Runner |
|---|---|
| `windows`, `x64` | Windows (x86 and x64 are built on the same runner) |
| `docker`, `x64` | Docker executor on x64, image `opsi-builder:deb9`. Runs the job `build:opsi-script:linux:x64` and the jobs `binaryindex:*`, which push one target each (for example `binaryindex:opsi-script:windows:x64`). |
| `docker`, `arm64` | Docker executor on arm64, image `opsi-builder:deb9` |
| `macos`, `x64` | macOS on Intel |
| `macos`, `arm64` | macOS on Apple Silicon |

How to set up the runners is described in [Runner setup](#runner-setup).

## 5. Run the pipeline

- **For a release**: push the tag created in step 3 (`git push origin opsi-script_<version>`). The pipeline starts automatically.
- **For a test**: in GitLab go to `uib/lazarus` -> `Build` -> `Pipelines`. Either start a new pipeline and choose `PROJECT_NAME`, or open a pipeline with the status `blocked` and run its jobs manually.

## 6. Build the opsi-script package

1. (Optional) Build the helper tools that are pulled by `opsi-script/opsi-dev-tool.yml`:
    - `opsi-laz-gui-test`: build it with CI/CD by the tag `opsi-laz-gui-test_<version>`, or run the pipeline manually with `PROJECT_NAME` = `opsi_laz_gui_test`, as described in step 5.
    - `opsiwinstxmlplugin`: there is no CI/CD, build it manually.

2. (Optional) Check and update the versions of the pulled binaries in `opsi-script/opsi-dev-tool.yml`.

3. Perform steps 1 to 5 to build the binaries.

4. In GitLab go to `uib/opsi-script` and continue with the `README.md` there.

## Helper tools

The helper tools have their own version in their project file and are released in the same way. The prefix of the tag selects the project. The pipeline starts automatically and builds only this project:

| Tag | Project (`PROJECT_NAME`) | Project file |
|---|---|---|
| `opsi-script_<version>` | `opsiscript` | `opsi-script/opsiscript.lpi` |
| `opsi-laz-gui-test_<version>` | `opsi_laz_gui_test` | `helper/opsi-laz-gui-test/opsi_laz_gui_test.lpi` |
| `opsi-client-systray_<version>` | `opsi_client_systray` | `helper/opsi-client-systray/opsi_client_systray.lpi` |
| `opsi-notifier_<version>` | `notifier` | `helper/notifier/notifier.lpi` |

Set the version in the project file and, for macOS, in the plist (`info-ossyst.plist` for `opsi-client-systray`, `info-opsi-notifier.plist` for `opsi-notifier`) before you create the tag. Only `opsi-script` has a changelog, and only for `opsi-script` the job `init:version` checks the version against the tag. The tag has to be on a commit that contains the tag rules in the `workflow` of `.gitlab-ci.yml`. For a different project or a test run, start the pipeline manually and choose `PROJECT_NAME`.

## Structure of the binaryindex archives

Every archive contains its files directly, without a surrounding directory. The consumer chooses the target directory with `destination` in `opsi-dev-tool.yml` and needs no `post-script` to move files. Directories are pushed with `opsi-dev-cli binary push --flat` (requires a version of `opsi-dev-cli` with `--flat`).

| Product (`--product`) | Content of the archive |
|---|---|
| `opsi-script-bin` | `opsi-script[.exe]`<br>Windows: `opsiwinstxmlplugin.exe`<br>Linux and macOS: `opsi-script-gui`, `opsi-laz-gui-test` |
| `opsi-laz-gui-test` | `opsi-laz-gui-test` |
| `opsi-client-systray` | `opsi-client-systray[.exe]`, `locale/*.po`<br>Linux: `opsi-client-systray.desktop`<br>macOS: all files in the directory `MacOS/` (executable, `locale/`, `opsi_client_systray_bw16.ico`). The client agent adds the OpenSSL libraries in `Frameworks/`. |
| `opsi-notifier` | `opsi-notifier[.exe]`, `notifier.d/` |

## Runner setup

Set up all runners with the opsi products from `uib/opsiproducts`:

- **Runner software**: product `gitlab-runner`. Register the runners with their tags in the property `runners`. For the Docker runners use the executor `docker` with the tags `docker` and `x64` or `arm64`.
- **Lazarus on Windows and macOS**: product `lazarus-ide` with version `4.8`.
    - On Windows keep the default value `32 with 64bit cross` of the property `install_architecture`. It installs to `C:\lazarus` and can build x86 and x64, which is the path used by the CI.
    - On macOS the product installs Lazarus and FPC to `/Applications/Lazarus` and the Xcode command line tools if they are missing. It selects the Apple Silicon version automatically on an arm64 Mac.
- **Linux**: nothing to install. Lazarus 4.8 and FPC 3.2.2 are part of the image `opsi-builder:deb9` (build arguments `LAZARUS_VERSION` and `FPC_VERSION`).

The Lazarus version is 4.8 everywhere. FPC is 3.2.2, only on macOS it is 3.2.4rc1.

## Signing of the binaries in the CI

The CI signs the binaries with `opsi-dev-cli`.

- **Windows**: the `binaryindex:*` jobs sign the `.exe` files with `opsi-dev-cli signserver sign` before they upload them. `opsi-dev-cli` reads the access data of the signserver from the CI/CD variables `CODESIGN_SERVER_URL`, `CODESIGN_SERVER_USERNAME` and `CODESIGN_SERVER_PASSWORD`.
- **macOS**: the jobs `sign:<project>:macos:<arch>` (stage `sign`) sign the binaries on the macOS runners with `opsi-dev-cli apple sign` (Developer ID certificate, hardened runtime, timestamp).
    - The `binaryindex:*` jobs use only the artifacts of these jobs, so a macOS binary is never uploaded unsigned.
    - The binaries are not notarized (`opsi-dev-cli apple sign-and-notarize` would do that).
    - The sign jobs pass the `*.entitlements` file of the project to `opsi-dev-cli` (`--entitlements`, variable `SIGN_ENTITLEMENTS`; requires `opsi-dev-cli` 2.6.0 or newer). `opsi-script` and `opsi-client-systray` use `disable-library-validation` to load the OpenSSL libraries, which are signed by someone else.
- **Requirements on the macOS runners**, as described in the section "Runner setup" of the README of `opsi-dev-tools`:
    - The runner runs as LaunchAgent in the GUI session of the runner user (property `macos-service-mode` = `launchagent` of the product `gitlab-runner`).
    - The Developer ID Application certificate with its private key and the intermediate certificate are in the login keychain of the runner user.
- **CI/CD variables for macOS**: `APPLE_SIGN_CERTIFICATE` (file), `APPLE_SIGN_LOGIN_KEYCHAIN_PASSWORD`, `OPSIDEVTOOLS_INSTALLER_URL_MACOS_X64` and `OPSIDEVTOOLS_INSTALLER_URL_MACOS_ARM64` (installer of `opsi-dev-cli`, the sign jobs install it on the runner). The sign jobs fail if they cannot sign.
