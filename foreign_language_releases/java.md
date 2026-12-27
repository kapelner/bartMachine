# Releasing the Java package (`java/`) to Maven Central

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check java
```

It builds the Linux x86-64 `libbart.so` (`java/build_native.sh`), runs the tests (`mvn clean package`, without `-DskipTests` under `--check`)
and leaves `bartmachine-X.Y.Z.jar`, `bartmachine-X.Y.Z-sources.jar` and `bartmachine-X.Y.Z-javadoc.jar` in
`foreign_language_releases/temp_install/java/out/`. These jars hold only the `linux-x86_64` library: they show that the package builds and its
tests pass, but they are not what goes to Maven Central (CI builds the jar with all five libraries). Every step below assumes the script ran
cleanly on the release commit (version set in `java/pom.xml`, entry added to `java/CHANGELOG.md`, committed, clean `git status`).

## Release, step by step

1. First release only: make the Central Portal account, the user token and the GPG key ("One-time setup" below).
2. First release only: in the repository's settings on GitHub, create the environment `maven-central` and set its secrets
   `MAVEN_CENTRAL_USERNAME`, `MAVEN_CENTRAL_PASSWORD` (the user token), `MAVEN_GPG_PRIVATE_KEY` (`gpg --armor --export-secret-keys KEYID`) and
   `MAVEN_GPG_PASSPHRASE`, as the top of `.github/workflows/release-java.yml` lists them.
3. First release only: check that the name is still free (`https://repo.maven.apache.org/maven2/io/github/kapelner/` answers 404).
4. Tag the release commit and push the tag. This starts `release-java.yml`:
   ```sh
   git tag -a java-vX.Y.Z -m "bartmachine X.Y.Z for Java"
   git push origin java-vX.Y.Z
   ```
   The workflow builds the five native libraries (`native-libraries.yml`), places them in `java/native/`
   (`scripts/place_native_libraries.sh`), checks that the tag equals the POM's version and that `CHANGELOG.md` mentions it, runs
   `mvn -B -Prelease -Dgpg.signer=bc deploy` (builds, tests on Linux x86-64, signs, uploads the bundle), checks that the jar holds five
   libraries, keeps the jars and signatures as the artifact `java-release`, and makes the GitHub release.
5. Open <https://central.sonatype.com/publishing/deployments>. The deployment waits there as "Validated" (`autoPublish` is `false`). Look at the
   files, then press **Publish**; or press **Drop** to throw it away. A failure is shown under "Validation Results".
6. After publishing, check <https://central.sonatype.com/artifact/io.github.kapelner/bartmachine> and, later,
   `https://javadoc.io/doc/io.github.kapelner/bartmachine`.
7. Announce (below).

If the workflow cannot be used, the same release by hand: download the five `libbart-*` artifacts of a run of `native-libraries.yml` into one
folder, then

```sh
scripts/place_native_libraries.sh <that folder> java java/native
cd java
mvn -Prelease deploy                     # with the token in ~/.m2/settings.xml and the GPG key in your keyring
```

and continue with step 5. The tag is pushed in either case.

8. First release only, once the package is published: its download badge. Maven Central shows the download count only to the publisher: read
   it on central.sonatype.com (signed in), write it with the date in `java.total` and `java.as_of` of `scripts/badges/counts.json` on
   `master`, and start `download-badges.yml` (`gh workflow run download-badges.yml`). Do the same from time to time after. Once the file
   `java.json` is on the branch `badges`, add the badge at the top of the repository's `README.md`, after the CRAN download badges, and to
   `java/README.md`, and check that it shows a number:

   ```markdown
   [![Maven Central downloads](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fkapelner%2FbartMachine%2Fbadges%2Fjava.json)](https://central.sonatype.com/artifact/io.github.kapelner/bartmachine)
   ```

## Explanations

Coordinates: `io.github.kapelner:bartmachine:2.3.0`. Checked on 2026-12-18 against Sonatype's documentation (links below). "Not checked" marks what
I could not verify.

### What the script does

`ready_releases.sh java` uses the newest JDK 22 or later in `/usr/lib/jvm` (the POM needs the foreign function API), builds
`java/native/linux-x86_64/libbart.so` with `java/build_native.sh`, and runs `mvn clean package` with a private Maven repository under
`temp_install/.cache/m2`. It does not use the profile `release`, so it neither signs nor requires the other four libraries.

### Is the name free?

`https://repo.maven.apache.org/maven2/io/github/kapelner/` answered 404 on 2026-12-18: nothing is published under that namespace, so the
artifact `bartmachine` is free there. The namespace itself is yours by your GitHub login (next section); nobody else can take it.

### One-time setup

1. **Account and namespace.** Sign in at <https://central.sonatype.com> with GitHub. Someone who signs up with GitHub gets the verified
   namespace `io.github.<github username>` automatically, here `io.github.kapelner`; an organization's name is not supported this way. If no
   namespace appears, write to central-support@sonatype.com. ([register](https://central.sonatype.org/register/central-portal/),
   [namespaces](https://central.sonatype.org/register/namespace/))
2. **A user token.** <https://central.sonatype.com/usertoken> > "Generate User Token", give it a name and an expiry. It is a username and a
   password, shown once. ([token](https://central.sonatype.org/publish/generate-portal-token/)) For a release by hand, put it in
   `~/.m2/settings.xml`:
   ```xml
   <settings><servers><server><id>central</id><username>TOKEN-USERNAME</username><password>TOKEN-PASSWORD</password></server></servers></settings>
   ```
   The id `central` is what `publishingServerId` in `java/pom.xml` names. In CI, `actions/setup-java` writes the same server from the secrets.
3. **A GPG key**, since every file needs a signature. ([GPG](https://central.sonatype.org/publish/requirements/gpg/))
   ```sh
   gpg --gen-key
   gpg --list-keys
   gpg --keyserver keyserver.ubuntu.com --send-keys <KEYID>
   ```
   Supported key servers: keyserver.ubuntu.com, keys.openpgp.org, pgp.mit.edu. Central verifies against the primary key; the page says to
   remove signing subkeys if you have them. In CI, `maven-gpg-plugin`'s BouncyCastle signer (`-Dgpg.signer=bc`) reads the key and passphrase
   from `MAVEN_GPG_KEY` and `MAVEN_GPG_PASSPHRASE`: no gpg agent or keyring on the runner.
4. There is **no trusted publishing** (OIDC without a token) on the pages I read: publishing from GitHub Actions needs the token and the GPG key
   as secrets. (Not found, which is not proof that it does not exist.)

### What Central requires, and where the POM has it

([requirements](https://central.sonatype.org/publish/requirements/)) Each is in `java/pom.xml` already:

| Requirement | Where |
|---|---|
| `groupId`, `artifactId`, a version that is not `-SNAPSHOT` | top of the POM |
| `name`, `description`, `url` | present |
| `licenses` | MIT, and those of the code of others in the native libraries (`bindings/LICENSES`) |
| `developers` | Adam Kapelner |
| `scm` (`connection`, `developerConnection`, `url`) | present; fix the branch in `url` if the default branch is not `master` |
| `-sources.jar` and `-javadoc.jar` | `maven-source-plugin`, `maven-javadoc-plugin` (always on) |
| `.asc` signature of every file | `maven-gpg-plugin`, profile `release` |
| `.md5` and `.sha1` | made by `central-publishing-maven-plugin` |

### Prebuilt binaries per platform

The jar holds the engine for every platform under `io/github/kapelner/bartmachine/native/<os>-<arch>/` and unpacks the right one. The profile
`release` refuses to build unless these five files are in `java/native/`:

```
linux-x86_64/libbart.so   linux-aarch64/libbart.so   macos-aarch64/libbart.dylib   macos-x86_64/libbart.dylib   windows-x86_64/bart.dll
```

`java/build_native.sh` makes the one for the machine it runs on; that is the only one the script makes. The five are built on GitHub Actions
runners by `.github/workflows/native-libraries.yml`, uploaded as artifacts `libbart-<platform>`, and downloaded into `java/native/` in the job that
makes the jar. The questions to decide for each platform, and how that workflow answers them according to its header (not yet run on GitHub):

- Linux: build on the oldest distribution you want to support (or in a `manylinux` container), since the library needs the glibc and libstdc++
  it was built with or newer. It links `libgomp` dynamically. The workflow builds in `manylinux_2_28`.
- macOS: Apple's clang has no OpenMP; either install `libomp` and ship it beside the library, or build without OpenMP (one thread). The
  workflow builds without OpenMP.
- Windows: MSVC's OpenMP runtime (`vcomp140.dll`) must be on the user's machine, or build with MinGW and link the runtime statically. The
  workflow uses MinGW with the runtimes linked statically.

Only `linux-x86_64` was built and tested here.

### Dry runs and a test registry

- `mvn -Prelease verify` builds, tests and signs, and uploads nothing; it needs the five libraries in `java/native/`.
- To make the bundle without uploading it, set `<skipUpload>true</skipUpload>` in the configuration of `central-publishing-maven-plugin`:
  `mvn -Prelease deploy` then leaves `target/central-publishing/central-bundle.zip` and stops. (The option is documented; I did not run it.)
- Until you press Publish nothing is public, so a deployment waiting as "Validated" is the dry run with the real registry.
  ([publishing with Maven](https://central.sonatype.org/publish/publish-portal-maven/); the plugin does not work with Maven 4.)
- A test registry: Central has none, but **snapshots** work as one. Enable them for the namespace
  (<https://central.sonatype.com/publishing/namespaces> > "Enable SNAPSHOTs"), set the version to `2.3.0-SNAPSHOT`, and `mvn deploy`. Snapshots
  are not validated, can be overwritten, and are removed after about 90 days.
  ([snapshots](https://central.sonatype.org/publish/publish-portal-snapshots/))

### What reviewers check

Nobody reviews a release by hand. Central validates the bundle by machine: the POM fields above, sources and Javadoc jars, signatures that
verify against a key on a key server, and checksums. A failure is shown under "Validation Results" of the deployment.

### Announcing

- The README of the repository and the `CHANGELOG.md` of the package; the GitHub release for the tag `java-vX.Y.Z` (made by the workflow).
- <https://central.sonatype.com/artifact/io.github.kapelner/bartmachine> appears by itself; javadoc.io serves the Javadoc of anything on Central
  at `https://javadoc.io/doc/io.github.kapelner/bartmachine` (not checked for this artifact, as it does not exist yet).
- Where Java people who do statistics look: the r/java and r/MachineLearning subreddits, the Java channels of the "awesome" lists
  (`awesome-java`, `awesome-machine-learning` take pull requests), and the bartMachine site. (My suggestion; no official place exists.)

### Later releases, and a bad one

- Raise the patch of `<version>` in the POM (the major.minor is the engine's: `scripts/sync_version.py` sets it from
  `bartMachine/DESCRIPTION`), add to `CHANGELOG.md`, run the script, tag, Publish.
- **A published version cannot be changed or deleted**: "No" is Central's answer. Publish a fixed version (`2.3.1`) and say in the changelog
  that the bad one should not be used. ([FAQ](https://central.sonatype.org/faq/can-i-change-a-component/))
- A deployment that is validated but not yet published can be dropped, in the portal or through the API.
