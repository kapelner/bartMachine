# Releasing the C# package (`csharp/`) to nuget.org

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check csharp
```

It builds the Linux x86-64 `libbart.so` (`java/build_native.sh`), copies it to `csharp/runtimes/linux-x64/native/`, runs `dotnet test` (under
`--check`) and packs `BartMachine.X.Y.Z.nupkg` (and its `.snupkg`) into `foreign_language_releases/temp_install/csharp/out/`. That package
holds only the `linux-x64` runtime: it is for the local checks below, not for nuget.org (CI's `-p:AllPlatforms=true` build adds the other
four). Every step below assumes the script ran cleanly on the release commit (`<Version>` set in `csharp/src/BartMachine/BartMachine.csproj`,
entry added to `csharp/CHANGELOG.md`, committed, clean `git status`).

## Release, step by step

1. First release only: make the nuget.org account ("One-time setup" below) and check that the id is still free
   (`https://api.nuget.org/v3-flatcontainer/bartmachine/index.json` answers 404).
2. First release only: on nuget.org, add a trusted publishing policy (owner `kapelner`, repository `bartMachine`, workflow file
   `release-csharp.yml`, environment `nuget`); on GitHub, create the environment `nuget` and set the secret `NUGET_USER` (the nuget.org user
   name, not the e-mail). If nuget.org refuses a policy for a package that does not exist yet, see step 5.
3. Optional, Linux only: use the local package from a folder, the check that `dotnet test` cannot make (that the native library is found
   from the package):
   ```sh
   dotnet nuget add source $PWD/foreign_language_releases/temp_install/csharp/out --name local
   ```
   then, in an empty console project, `dotnet add package BartMachine --version X.Y.Z` and run a fit.
4. Tag the release commit and push the tag. This starts `release-csharp.yml`:
   ```sh
   git tag -a csharp-vX.Y.Z -m "BartMachine X.Y.Z for C#"
   git push origin csharp-vX.Y.Z
   ```
   The workflow builds the five native libraries (`native-libraries.yml`), places them in `csharp/runtimes/`
   (`scripts/place_native_libraries.sh`), checks that the tag equals `<Version>` and that `CHANGELOG.md` mentions it, runs the tests, packs with
   `-p:AllPlatforms=true`, checks that the package holds five libraries, keeps it as the artifact `csharp-release`, pushes it through trusted
   publishing (the `.snupkg` goes along), and makes the GitHub release.
5. First release only, if trusted publishing could not be set up: the workflow stops before the push. Download the artifact `csharp-release`
   of that run and push its package by hand with an API key, then add the policy:
   ```sh
   dotnet nuget push BartMachine.X.Y.Z.nupkg --api-key <KEY> --source https://api.nuget.org/v3/index.json
   ```
6. Wait for validation and indexing (usually under 15 minutes; until then the version is under "Unlisted Packages"), then check the package's
   page on nuget.org.
7. Announce (below).

8. First release only, once the package page is up: add its download badge at the top of the repository's `README.md`,
   after the CRAN download badges, and to `csharp/README.md`, then check that it shows a number, not "package not found":

   ```markdown
   [![NuGet downloads, total](https://img.shields.io/nuget/dt/BartMachine?label=NuGet%20downloads)](https://www.nuget.org/packages/BartMachine)
   ```

## Explanations

Package id: `BartMachine`, version 2.3.0. Checked on 2026-12-18 against Microsoft's documentation (links below). "Not checked" marks what I
could not verify.

### What the script does

`ready_releases.sh csharp` builds `libbart.so` with `java/build_native.sh` (shared with Java and PHP, once per run), puts it in
`csharp/runtimes/linux-x64/native/`, and runs `dotnet pack src/BartMachine -c Release -o temp_install/csharp/out` without `AllPlatforms`, so
the check for the five libraries is off. It then checks that the package holds `runtimes/linux-x64/native/libbart.so`. Without `-o`, `dotnet
pack` writes to `csharp/artifacts/` (`PackageOutputPath`).

### Is the name free?

`https://api.nuget.org/v3-flatcontainer/bartmachine/index.json` answered 404 on 2026-12-18: there is no package with the id `BartMachine`
(ids are not case-sensitive). The first push takes the id.

### One-time setup

1. **Account.** Sign in at <https://www.nuget.org> with a Microsoft account and make a nuget.org account. The username cannot be changed
   later. Two-factor authentication on the Microsoft account is required.
   ([accounts](https://learn.microsoft.com/en-us/nuget/nuget-org/individual-accounts))
2. **Trusted publishing** (recommended, no long-lived secret): on nuget.org, your user menu > Trusted Publishing, add a policy with Repository
   Owner `kapelner`, Repository `bartMachine`, Workflow File (the file's name only: `release-csharp.yml`) and, if you use one, the Environment
   (`nuget` in that workflow). The workflow then asks GitHub for an identity token and trades it for an API key that lives one hour.
   ([trusted publishing](https://learn.microsoft.com/en-us/nuget/nuget-org/trusted-publishing)) Whether a policy can be made before the
   package exists is not stated on that page; if nuget.org refuses, do the first push with an API key (next item) and add the policy after.
3. **Or an API key**: user menu > API Keys > Create, scope "Push", glob pattern `BartMachine`, an expiry. It is shown once.
   ([scoped keys](https://learn.microsoft.com/en-us/nuget/nuget-org/scoped-api-keys))
4. Optional: reserve the id prefix by mail to account@nuget.org. The criteria favour prefixes that identify their owner; a single package id
   hardly needs it. ([prefix reservation](https://learn.microsoft.com/en-us/nuget/nuget-org/id-prefix-reservation))

### Prebuilt binaries per platform

The package carries the engine under `runtimes/<rid>/native/`, the layout .NET reads by itself
([native files](https://learn.microsoft.com/en-us/nuget/create-packages/native-files-in-net-packages)). `dotnet pack -p:AllPlatforms=true`
refuses to pack unless these are in `csharp/runtimes/`:

```
linux-x64/native/libbart.so   linux-arm64/native/libbart.so   osx-arm64/native/libbart.dylib   osx-x64/native/libbart.dylib   win-x64/native/bart.dll
```

`csharp/build_native.sh` makes the one for the machine it runs on. The five are built on GitHub Actions runners by `native-libraries.yml` and
collected before packing by `release-csharp.yml`. The same cautions as for every language apply (old glibc on Linux, OpenMP on macOS and
Windows; `java.md` says how `native-libraries.yml` handles them); only `linux-x64` was built and tested here. nuget.org's size limit is about
250 MB; one library is about 1.4 MB.

### The push, by hand and from CI

By hand, from a folder holding all five runtimes (for example the artifact `csharp-release`; the local package has only `linux-x64`):

```sh
unzip -l BartMachine.X.Y.Z.nupkg              # look: lib/net8.0/, runtimes/*/native/, README.md, LICENSE
dotnet nuget push BartMachine.X.Y.Z.nupkg --api-key <KEY> --source https://api.nuget.org/v3/index.json
```

The `.snupkg` (symbols) beside it is pushed along. With trusted publishing, `release-csharp.yml` does, in outline:

```yaml
permissions:
  id-token: write
steps:
  - uses: NuGet/login@v1
    id: login
    with:
      user: ${{ secrets.NUGET_USER }}
  - run: dotnet nuget push artifacts/*.nupkg --api-key ${{ steps.login.outputs.NUGET_API_KEY }} --source https://api.nuget.org/v3/index.json
```

Validation and indexing usually take under 15 minutes; until then the version is under "Unlisted Packages".
([publish](https://learn.microsoft.com/en-us/nuget/nuget-org/publish-a-package))

### A dry run and a test registry

- A dry run without any registry: step 3, using the package from a folder. This checks what `dotnet test` cannot: that the native library is
  found from the package. I did this check here in part (see `csharp/TESTED.md`).
- A test registry: <https://int.nugettest.org> is nuget.org's integration environment ("Data may not be preserved"); it needs its own account.
  Its push URL is not in the documentation I read (not checked).

### What reviewers check

Nobody reviews by hand. nuget.org scans for viruses and validates the package (and the signature of the repository). What users see on the
package's page comes from the project file, all present: the README (`PackageReadmeFile`), the license file `LICENSES` (`PackageLicenseFile`: all the licenses), the project and
repository URLs, tags. An icon (`PackageIcon`, PNG 128x128) is missing: optional.
([best practices](https://learn.microsoft.com/en-us/nuget/create-packages/package-authoring-best-practices))

### Announcing

- The README of the repository and `CHANGELOG.md`; a GitHub release with the tag `csharp-vX.Y.Z` (made by the workflow).
- Where .NET people who do statistics and ML look: r/dotnet and r/csharp, the .NET channel of the "awesome" lists (`awesome-dotnet` takes pull
  requests), the ML.NET community discussions, and the bartMachine site. (My suggestion; no official place exists.)

### Later releases, and a bad one

- Raise the patch of `<Version>` in `src/BartMachine/BartMachine.csproj` (the major.minor is the engine's: `scripts/sync_version.py`
  sets it from `bartMachine/DESCRIPTION`), add to `CHANGELOG.md`, run the script, tag. A version number can never be used
  twice.
- **A version cannot be deleted** by its owner. **Unlist** it (Manage package > Listing > uncheck "List in search results"): it disappears from
  search, and projects that pin it still restore. **Deprecate** it (Manage package > Deprecation) with the reason "has critical bugs" and the
  fixed version as the alternative: clients then warn.
  ([deleting](https://learn.microsoft.com/en-us/nuget/nuget-org/policies/deleting-packages),
  [deprecating](https://learn.microsoft.com/en-us/nuget/nuget-org/deprecate-packages))
