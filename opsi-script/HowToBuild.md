# How to build a new opsi-script binary
1. Set the new version `<major>.<minor>.<revision>.<build>` (e.g. 4.12.23.3) in all of these files:
    - `lazarus/opsi-script/opsiscript.lpi`: `MajorVersionNr`, `MinorVersionNr`, `RevisionNr` and `BuildNr` in `<VersionInfo>`.
    - `lazarus/opsi-script/info-os.plist` and `lazarus/opsi-script/info-osgui.plist`: `CFBundleShortVersionString` (important for MacOS code signing). Leave `CFBundleVersion` unchanged.
    - `lazarus/opsi-script/CHANGELOG.md`: add a new entry `## [<version>] - <YYYY-MM-DD>` at the top, directly below the introduction. Group the changes under `### New`, `### Changed`, `### Fixed` or `### Removed` and end each entry with the name of the person who made the change. Describe only changes that are relevant for users.

2. Commit the changes, e.g. `[chg] Set version to 4.12.23.3`. The commit message format is defined in `opsi-spec` (`development/git-commits.md`).

3. Create the tag `opsi-script_<version>` on this commit (e.g. `git tag opsi-script_4.12.23.3`). The tag name must match exactly `opsi-script_` followed by four numbers, otherwise the pipeline does not check the version. Do not push the tag until the version commit is on the remote branch.

    The job `init:version` fails early if the version in `opsiscript.lpi`, in both plist files or in the latest `CHANGELOG.md` entry does not match the tag. In that case fix the files, move the tag and push it again.

4. Check gitlab runners:
In GitLab under `uib/lazarus` go to `Settings -> CI/CD -> Runners` and check that all runners for compiling opsi-script are online. The jobs select the runner by tag:
    - `windows` and `x64`: Windows (x86 and x64 are built on the same runner)
    - `docker` and `x64`: Docker executor on x64, image `opsi-builder:deb9`. Runs the job `build:opsi-script:linux:x64` and the jobs `binaryindex:*`, which push one target each (for example `binaryindex:opsi-script:windows:x64`).
    - `docker` and `arm64`: Docker executor on arm64, image `opsi-builder:deb9`
    - `macos` and `x64`: macOS on Intel
    - `macos` and `arm64`: macOS on Apple Silicon

    How to set up the runners (all with the opsi products from `uib/opsiproducts`):
    - **Runner software**: product `gitlab-runner`. Register the runners with their tags in the property `runners`. For the Docker runners use the executor `docker` with the tags `docker` and `x64` or `arm64`.
    - **Lazarus on Windows and macOS**: product `lazarus-ide` with version `4.8`. On Windows keep the default property `install_architecture` = `32 with 64bit cross`: it installs to `C:\lazarus` and can build x86 and x64, which is the path used by the CI. On macOS the product installs Lazarus and FPC to `/Applications/Lazarus` and the Xcode command line tools if they are missing. It selects the Apple Silicon version automatically on an arm64 Mac.
    - **Linux**: nothing to install. Lazarus 4.8 and FPC 3.2.2 are part of the image `opsi-builder:deb9` (build argument `LAZARUS_VERSION`).

    Signing of the binaries in the CI (with `opsi-dev-cli`):
    - **Windows**: the `binaryindex:*` jobs sign the `.exe` files with `opsi-dev-cli signserver sign` before they upload them. `opsi-dev-cli` reads the access data of the signserver from the CI/CD variables `CODESIGN_SERVER_URL`, `CODESIGN_SERVER_USERNAME` and `CODESIGN_SERVER_PASSWORD`.
    - **macOS**: the jobs `sign:<project>:macos:<arch>` (stage `sign`) sign the binaries on the macOS runners with `opsi-dev-cli apple sign` (Developer ID certificate, hardened runtime, timestamp). The `binaryindex:*` jobs use only the artifacts of these jobs, so a macOS binary is never uploaded unsigned. The binaries are not notarized (`opsi-dev-cli apple sign-and-notarize` would do that). The sign jobs pass the `*.entitlements` file of the project to `opsi-dev-cli` (`--entitlements`, variable `SIGN_ENTITLEMENTS`; requires `opsi-dev-cli` 2.6.0 or newer). `opsi-script` and `opsi-client-systray` use `disable-library-validation` to load the OpenSSL libraries, which are signed by someone else.
    - **Requirements on the macOS runners**, as described in the section "Runner setup" of the README of `opsi-dev-tools`: the runner runs as LaunchAgent in the GUI session of the runner user (property `macos-service-mode` = `launchagent` of the product `gitlab-runner`), the Developer ID Application certificate with its private key and the intermediate certificate are in the login keychain of the runner user.
    - **CI/CD variables for macOS**: `APPLE_SIGN_CERTIFICATE` (file) and `APPLE_SIGN_LOGIN_KEYCHAIN_PASSWORD`, and `OPSIDEVTOOLS_INSTALLER_URL_MACOS_X64` and `OPSIDEVTOOLS_INSTALLER_URL_MACOS_ARM64` (installer of `opsi-dev-cli`, the sign jobs install it on the runner). The sign jobs fail if they cannot sign.

    The Lazarus version is 4.8 everywhere. FPC is 3.2.2, only on macOS it is 3.2.4rc1.


5. Run CI/CD:
- **Manually (for testing)**: In `GitLab`under `uib/lazarus` go to `Build -> Pipelines` (left side panel). Click there on the `blocked` pipline symbole in column "Status" and run the jobs manually or run the jobs manually direct under the column "Stages". 
- **By tag (for release)**: Push the tag created in step 3 (`git push origin opsi-script_<version>`). Pipline should run automatically.

The helper tools have their own version in their project file and are released in the same way, with a tag whose prefix selects the project. The pipeline starts automatically and builds only this project:

| Tag | Project (`PROJECT_NAME`) | Project file |
|---|---|---|
| `opsi-script_<version>` | `opsiscript` | `opsi-script/opsiscript.lpi` |
| `opsi-laz-gui-test_<version>` | `opsi_laz_gui_test` | `helper/opsi-laz-gui-test/opsi_laz_gui_test.lpi` |
| `opsi-client-systray_<version>` | `opsi_client_systray` | `helper/opsi-client-systray/opsi_client_systray.lpi` |
| `opsi-notifier_<version>` | `notifier` | `helper/notifier/notifier.lpi` |

Structure of the binaryindex archives: every archive contains its files directly, without a surrounding directory. The consumer chooses the target directory with `destination` in `opsi-dev-tool.yml` and needs no `post-script` to move files. Directories are pushed with `opsi-dev-cli binary push --flat` (requires a version of `opsi-dev-cli` with `--flat`).

| Product (`--product`) | Content of the archive |
|---|---|
| `opsi-script-bin` | `opsi-script[.exe]`, Linux: `opsi-script-gui`, `opsi-laz-gui-test`, Windows: `shutdown.exe`, `opsiwinstxmlplugin.exe` |
| `opsi-laz-gui-test` | `opsi-laz-gui-test` |
| `opsi-client-systray` | `opsi-client-systray[.exe]`, `locale/*.po`; Linux: `opsi-client-systray.desktop`; macOS: all files in the directory `MacOS/` (executable, `locale/`, `opsi_client_systray_bw16.ico`), the client agent adds the OpenSSL libraries in `Frameworks/` |
| `opsi-notifier` | `opsi-notifier[.exe]`, `notifier.d/` |

Set the version in the project file, in the plist for macOS (`Info.plist`, `info-ossyst.plist` or `info-opsi-notifier.plist`) and in the changelog of the project before you create the tag. Only for `opsi-script` the job `init:version` checks the version against the tag. The tag has to be on a commit that contains the tag rules in the `workflow` of `.gitlab-ci.yml`. For a different project or a test run, start the pipeline manually and choose `PROJECT_NAME`.


# How to build a new opsi-script package

1. (OPTIONAL) Build opsi-script helper tools if necessary (helper tools are listed in `lazarus/opsi-script/opsi-dev-tool.yml`):
    - opsi-laz-gui-test: build binary with CI/CD by the tag `opsi-laz-gui-test_<version>` (or run the pipeline manually with PROJECT_NAME = opsi_laz_gui_test) as described in step 5 `How to build a new opsi-script binary`
    - For all other tools actual there is no CI/CD available thus build tool manually.

2. (OPTIONAL): Check/Update the versions in `lazarus/opsi-script/opsi-dev-tool.yml`

3. Perform the steps as decribed in `How to build a new opsi-script binary`

4. In GitLab go to `uib/opsi-script` and continue with the `readme.md` there.