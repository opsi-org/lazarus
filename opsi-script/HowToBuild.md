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
    - `laz-windows`: Windows (x86 and x64 are built on the same runner)
    - `docker` and `x64`: Docker executor on x64, image `opsi-builder:deb9`. Runs the job `build:opsi-script:linux:x64` and the job `binaryindex:opsi-script`.
    - `docker` and `arm64`: Docker executor on arm64, image `opsi-builder:deb9`
    - `laz-macos-x64`: macOS on Intel
    - `laz-macos-arm64`: macOS on Apple Silicon

    How to set up the runners (all with the opsi products from `uib/opsiproducts`):
    - **Runner software**: product `gitlab-runner`. Register the runners with their tags in the property `runners`. For the Docker runners use the executor `docker` with the tags `docker` and `x64` or `arm64`.
    - **Lazarus on Windows and macOS**: product `lazarus-ide` with version `4.8`. On Windows keep the default property `install_architecture` = `32 with 64bit cross`: it installs to `C:\lazarus` and can build x86 and x64, which is the path used by the CI. On macOS the product installs Lazarus and FPC to `/Applications/Lazarus` and the Xcode command line tools if they are missing. It selects the Apple Silicon version automatically on an arm64 Mac.
    - **Linux**: nothing to install. Lazarus 4.8 and FPC 3.2.2 are part of the image `opsi-builder:deb9` (build argument `LAZARUS_VERSION`).

    The Lazarus version is 4.8 everywhere. FPC is 3.2.2, only on macOS it is 3.2.4rc1.


5. Run CI/CD:
- **Manually (for testing)**: In `GitLab`under `uib/lazarus` go to `Build -> Pipelines` (left side panel). Click there on the `blocked` pipline symbole in column "Status" and run the jobs manually or run the jobs manually direct under the column "Stages". 
- **By tag (for release)**: Push the tag created in step 3 (`git push origin opsi-script_<version>`). Pipline should run automatically.


# How to build a new opsi-script package

1. (OPTIONAL) Build opsi-script helper tools if necessary (helper tools are listed in `lazarus/opsi-script/opsi-dev-tool.yml`):
    - opsi-laz-gui-test: build binary with CI/CD (PROJECT_NAME = opsi_laz_gui_test) as described in step 5 `How to build a new opsi-script binary`
    - For all other tools actual there is no CI/CD available thus build tool manually.

2. (OPTIONAL): Check/Update the versions in `lazarus/opsi-script/opsi-dev-tool.yml`

3. Perform the steps as decribed in `How to build a new opsi-script binary`

4. In GitLab go to `uib/opsi-script` and continue with the `readme.md` there.