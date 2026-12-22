# Releasing the Ruby gem `bartmachine` to RubyGems.org

Part of [Releasing bartMachine for other languages](README.md), whose rules apply to every language.

## Start here

```sh
foreign_language_releases/ready_releases.sh --check ruby
```

It copies the engine into `ruby/ext/bartmachine/engine`, builds the source gem with `gem build bartmachine.gemspec --strict` and leaves it as
`foreign_language_releases/temp_install/ruby/out/bartmachine-X.Y.Z.gem`; with `--check` it also installs that file in a throw-away folder and
loads it. A source gem is the same on every platform, so that file is what `.github/workflows/release-ruby.yml` will push, built again from
the tagged commit. Every step below assumes the script ran cleanly on the release commit (version set in `ruby/lib/bartmachine/version.rb`,
entry added to `ruby/CHANGELOG.md`, committed, clean `git status`).

## Release, step by step

`OUT=foreign_language_releases/temp_install/ruby/out` below.

1. First release only: make the RubyGems.org account and turn on MFA at the level "UI and API", create the pending trusted publisher, the
   environment `rubygems` and the variable `RUBYGEMS_OWNER_ID` ("Accounts and one-time setup" and "Trusted publishing" below).
2. First release only: check that the name is still free:
   ```sh
   curl -s -o /dev/null -w "%{http_code}\n" https://rubygems.org/api/v1/gems/bartmachine.json      # 404 when free
   ```
3. The gem's tests ran with `--check` (`bundle exec rake test`); if you ran the script without it, run them:
   ```sh
   cd ruby && bundle install && bundle exec rake test && cd ..      # compiles first; the engine is already in place
   ```
4. Look inside the gem: the engine must be there, compiled files must not.
   ```sh
   gem specification $OUT/bartmachine-X.Y.Z.gem          # metadata, licenses, files, extensions
   rm -rf $OUT/unpacked && gem unpack $OUT/bartmachine-X.Y.Z.gem --target $OUT/unpacked
   ls $OUT/unpacked/bartmachine-X.Y.Z/ext/bartmachine/engine      # VERSION, LICENSES, src, cpp, include
   find $OUT/unpacked -name '*.so' -o -name '*.o' -o -name '*.bundle'    # must print nothing
   ```
5. On macOS, with and without libomp, install the gem from the file and load it (the script did this on Linux only):
   ```sh
   gem install --local $OUT/bartmachine-X.Y.Z.gem --install-dir /tmp/bm-gems
   GEM_HOME=/tmp/bm-gems ruby -e 'require "bartmachine"; puts BartMachine::VERSION'
   ```
6. Tag and push the tag: `foreign_language_releases/tag_release.sh X.Y.Z ruby` (`--dry-run` first). The tag `ruby-vX.Y.Z` starts
   `.github/workflows/release-ruby.yml`, which
   - checks that the tag is `ruby-v` + `BartMachine::VERSION`, that its major.minor is `bartMachine/DESCRIPTION`'s, and that
     `ruby/CHANGELOG.md` mentions it;
   - vendors the engine, builds the gem with `gem build --strict` and checks its files (the engine in, no compiled files);
   - installs that gem file on Linux, macOS and Windows (compiling the extension) and runs `test_reference.rb`, `test_wrappers.rb` and
     `test_multiclass.rb` against the installed gem;
   - then, after the approval of the environment `rubygems` if you gave it a reviewer, pushes that same file by trusted publishing and makes
     the GitHub release of the tag (not marked latest) with the gem attached.
7. Check: `gem list --remote --exact bartmachine` shows bartmachine (X.Y.Z), usually within a minute. First release only: delete the variable
   `RUBYGEMS_OWNER_ID`. If the workflow cannot publish, the tested gem is its artifact `ruby-gem`: push it by hand (`gem signin`, then
   `gem push bartmachine-X.Y.Z.gem`, which asks for the MFA code).
8. First release only: add a second owner (`gem owner bartmachine --add OTHER_HANDLE_OR_EMAIL`).
9. Announce (below).

10. First release only, once the package page is up: add its download badge at the top of the repository's `README.md`,
   after the CRAN download badges, and to `ruby/README.md`, then check that it shows a number, not "package not found":

   ```markdown
   [![RubyGems downloads, total](https://img.shields.io/gem/dt/bartmachine?label=RubyGems%20downloads)](https://rubygems.org/gems/bartmachine)
   ```

## Explanations

Notes for the maintainer. Package: `ruby/` in kapelner/bartMachine, gem `bartmachine` 2.3.0 (module `BartMachine`), a native extension with Rice
and `extconf.rb`. Everything below was checked against the linked pages on 2026-12-18 unless a sentence is marked "(not checked)" or
"(could not verify: ...)". Registry rules change: re-read the linked page before you rely on a step.

`README.md`, `CHANGELOG.md` and the guide (`ruby/guide/`), which the gemspec lists or links to, exist.

### What the script does, and what it leaves to you

- It runs `python3 bindings/vendor.py ruby/ext/bartmachine/engine` (what `bundle exec rake vendor` does), which needs python3, g++ and R with
  RcppEigen, BH and dqrng (or `BART_INCLUDE_DIRS`, see the top of `bindings/vendor.py`).
- It builds with `gem build bartmachine.gemspec --strict`, which turns the warnings of the gemspec check into errors
  ([command reference](https://guides.rubygems.org/command-reference/)). `bundle exec rake build` makes the same gem without `--strict`, as
  `pkg/bartmachine-X.Y.Z.gem`; either file can be pushed.
- The engine is git-ignored, so step 4 checks that it is inside the gem. The gemspec's `s.files` takes `lib/**/*.rb` (not the compiled
  `lib/bartmachine/bartmachine.so`), so the `.so` is left out by construction; the `find` confirms it.
- With `--check` it runs `gem install --local --install-dir` on the file and `require "bartmachine"`. `gem install ./name.gem` is the test the
  guide gives ([Make your own gem](https://guides.rubygems.org/make-your-own-gem/)); `--install-dir` is listed by `gem help install` (RubyGems
  4.0.23). It also runs `bundle exec rake test`, on Linux only; `release-ruby.yml` runs the reference tests against the installed gem on
  Linux, macOS and Windows.
- API documentation: `bundle exec rake doc` builds YARD pages locally. rubydoc.info builds documentation for published gems by itself
  (not checked).

### Accounts and one-time setup

1. Create an account at https://rubygems.org/sign_up. You need an e-mail address, a handle and a password
   ([Publishing your gem](https://guides.rubygems.org/publishing/)).
2. Turn on multi-factor authentication before the first push. The gemspec sets `"rubygems_mfa_required" => "true"`, and for a gem with that
   metadata every owner must have MFA enabled to push
   ([Setting up multi-factor authentication](https://guides.rubygems.org/setting-up-multifactor-authentication/)). On the same page:
   - Methods: WebAuthn (security key, device biometrics or passkey; recommended) and an authenticator app (TOTP). No SMS.
   - Level: choose "UI and API". Then the web site, `gem signin`, `gem push`, `gem yank` and `gem owner` all ask for a code.
   - Recovery codes are shown once, when MFA is enabled. Store them.
3. Owners: the account that first pushes the gem owns it. Add a second owner afterwards so that the gem does not depend on one account:
   `gem owner bartmachine --add OTHER_HANDLE_OR_EMAIL` ([command reference](https://guides.rubygems.org/command-reference/)). RubyGems.org also
   has organizations; not checked.
4. On GitHub, create an environment named `rubygems` in the repository settings (`release-ruby.yml` publishes from it), with yourself as a
   required reviewer: a pushed version cannot be pushed again.

### Is the name free?

Checked on 2026-12-18 (2026-12-17 22:58 UTC): all answered HTTP 404, so no gem named `bartmachine` (or `bart_machine`) existed:

```sh
curl -s -o /dev/null -w "%{http_code}\n" https://index.rubygems.org/info/bartmachine            # 404
curl -s -o /dev/null -w "%{http_code}\n" https://rubygems.org/api/v1/gems/bartmachine.json      # 404
curl -s -o /dev/null -w "%{http_code}\n" https://rubygems.org/api/v1/gems/bart_machine.json     # 404
```

Check again on the day of the release, with the commands above or with
`gem search --remote --exact bartmachine` (lists the gem if it exists; output for a free name: not checked).

- The naming guide recommends lower case, underscores between the words of a module name (`bart_machine` for `BartMachine`), and a dash only for
  an extension of another gem ([Name your gem](https://guides.rubygems.org/name-your-gem/)). `bartmachine` in one word is allowed and matches the
  PyPI and npm names; users write `require "bartmachine"`.
- Whether RubyGems.org refuses names that are too similar to existing gems was not checked.
- A pending trusted publisher (below) names the gem; the guide does not say that it reserves the name (could not verify).

### Prebuilt binaries

A gem with an extension is published in one of two ways ([Gems with extensions](https://guides.rubygems.org/gems-with-extensions/)):

- **Source gem** (platform `ruby`): the gem holds the C++ sources, and `gem install` compiles them on the user's machine with `extconf.rb`. The
  user needs a C++17 compiler, `make`, the Ruby headers and the gem `rice`. This is what `ruby/bartmachine.gemspec` describes
  (`s.extensions = ["ext/bartmachine/extconf.rb"]`), what the script builds, and the ordinary form for a gem of this size.
- **Precompiled (platform) gems**: one gem per platform, for example `bartmachine-2.3.0-x86_64-linux.gem`, with the compiled library inside.
  Such a gem "normally bundles a shared library for every Ruby version it supports". They are built with rake-compiler:
  `rake cross native gem RUBY_CC_VERSION=3.3.11:3.4.9`. RubyGems picks the platform gem when one matches and the source gem otherwise (the last
  sentence: not checked in the guide).

[rake-compiler-dock](https://github.com/rake-compiler/rake-compiler-dock) is the usual tool for the second way: Docker images with cross
compilers and several Ruby versions, for `x86_64-linux`, `aarch64-linux`, the musl variants, `x64-mingw-ucrt`, `x86_64-darwin`, `arm64-darwin`
and others. It needs Docker and is run as

```sh
gem install rake-compiler-dock
rake-compiler-dock bash -c "bundle && rake cross native gem"      # RCD_PLATFORM selects the platform
```

Recommendation for 2.3.0: publish the source gem only. Reasons: the Rakefile has no cross-compilation settings (`ext.cross_compile`,
`ext.cross_platform`); the extension is C++ with Rice and OpenMP, and how the cross-compiled gems link the C++ and OpenMP runtime libraries is
not described in the rake-compiler-dock README (could not verify); a source gem and platform gems can be added later under the same version
scheme, because a new platform of an existing version is a separate file (not checked in the guides).

### OpenMP on macOS

Apple's compiler has OpenMP switched off and Apple ships no `libomp` ([R for macOS: OpenMP](https://mac.r-project.org/openmp/)). A source gem
bundles nothing, so on macOS the result depends on the user's machine (hence step 5). `ext/bartmachine/extconf.rb` tries `-fopenmp`, then
`-Xpreprocessor -fopenmp -lomp`; if neither links, it prints "OpenMP was not found: bartmachine will use one thread" and builds a
single-threaded extension with the same results. Put this in the README:

```sh
brew install libomp
gem install bartmachine -- --with-libomp-dir="$(brew --prefix libomp)"
```

A precompiled macOS gem would have to contain `libomp` (statically linked, or the dylib beside the extension); otherwise it is single-threaded.

### Trusted publishing or tokens

RubyGems.org supports trusted publishing from GitHub Actions (OIDC, no stored token) and API keys
([Trusted publishing](https://guides.rubygems.org/trusted-publishing/)). `.github/workflows/release-ruby.yml` uses trusted publishing.

#### Trusted publishing for a gem that does not exist yet

1. Log in, open https://rubygems.org/profile/oidc/pending_trusted_publishers and click "Create".
2. Fill in: Owner name `kapelner`, Repository name `bartMachine`, GitHub Actions workflow name `release-ruby.yml`, Environment `rubygems`,
   Gem name `bartmachine`. Leave the two "Workflow Repository" fields empty (they are for reusable workflows in another repository).
3. Click "Create Pending trusted publisher". After the first successful push it becomes an ordinary trusted publisher and you become the owner.
4. In the repository settings on GitHub, set the variable `RUBYGEMS_OWNER_ID` to the numeric id of your rubygems.org account (shown on the
   pending publishers page): the action passes it as `owner`, which a first push through a pending publisher needs. Delete it after the
   first release.

For an existing gem the same form is on the gem's page under "Trusted publishers".

The publishing job has `permissions: id-token: write` and `environment: rubygems`. The guide's example uses the action
`rubygems/release-gem@v1`, which does not fit this repository: it runs `bundle exec rake release`, which needs the Bundler release tasks
(`ruby/Rakefile` does not define them) and creates a tag `vX.Y.Z`, which here is a version of the R package. The workflow therefore uses
[rubygems/configure-rubygems-credentials](https://github.com/rubygems/configure-rubygems-credentials) (the action that `release-gem` calls
too), which exchanges the OIDC token for a short-lived key and exports it as `GEM_HOST_API_KEY` (checked in its `dist/index.js`, v2.2.0), and
then runs a plain `gem push` of the tested file. The action has no major-version tag, so it is pinned to `v2.2.0`.

#### API key

1. On rubygems.org: account settings, "API KEYS", "New API Key". Tick only the push scope, restrict the key to the gem once the gem exists, and
   set an expiry date ([API key scopes](https://guides.rubygems.org/api-key-scopes/)).
2. Use it for one command, without storing it in a file:
   `GEM_HOST_API_KEY=<the key> gem push foreign_language_releases/temp_install/ruby/out/bartmachine-X.Y.Z.gem`

For a first release done by hand, `gem signin` followed by `gem push` with the one-time code is enough; `gem signin` stores a key in the
credentials file ([Publishing your gem](https://guides.rubygems.org/publishing/)).

### Dry run

The guides describe no test instance of RubyGems.org and `gem push` has no dry-run option in the
[command reference](https://guides.rubygems.org/command-reference/) (could not verify that none exists elsewhere). What there is instead:

- The script and steps 3 to 5: build, test, inspect, install from the file. This tests everything except the upload itself.
- `gem push --host HOST` pushes to another server that speaks the same protocol, for example a private gem server you run yourself
  (which servers exist and how to set one up: not checked).
- Remember that a push to RubyGems.org cannot be taken back completely (below), and that several hundred services are notified of every
  push ([Removing a published gem](https://guides.rubygems.org/removing-a-published-gem/)). If in doubt, push a prerelease version first
  (`2.3.0.rc1`; `gem install` skips prereleases unless `--pre` is given: not checked).

### Review and automated checks

There is no human review. What is checked:

- `gem build` validates the gemspec (required fields, license identifiers, files that exist); `--strict` makes its warnings fatal.
- RubyGems.org refuses a push of an existing name by a non-owner, a version that was already pushed, and, for this gem, a push by an owner
  without MFA.
- A gem may be removed by the administrators if the name is objectionable or infringes on intellectual property
  ([Name your gem](https://guides.rubygems.org/name-your-gem/)).

### Tags

`ruby-vX.Y.Z` (made by `tag_release.sh`), because plain `v...` tags are versions of the R package; it is the trigger of `release-ruby.yml`.

### Announcing

1. RubyGems.org: the gem page shows the summary, the links from `s.metadata` and the versions.
2. The Ruby Toolbox (https://www.ruby-toolbox.com) lists every gem on RubyGems.org with at least one available release by itself. It reads the
   GitHub repository from `homepage` or `metadata["source_code_uri"]` (both set in the gemspec). To appear in a category, send a pull request
   to https://github.com/rubytoolbox/catalog
   ([Guide for library maintainers](https://www.ruby-toolbox.com/pages/docs/guides/guide_for_library_maintainers)).
3. Ruby Weekly (https://rubyweekly.com, published by Cooperpress): the site shows no submission form or address (could not verify how links are
   submitted; the usual way is to reply to an issue of the newsletter: not checked).
4. Other places the search turned up: RubyFlow (a community link log, https://rubyflow.com) and the Short Ruby newsletter, which takes
   proposals as GitHub issues at https://github.com/ShortRuby/submit (both not checked beyond the search result).
5. The GitHub release of the tag `ruby-vX.Y.Z`, made by `release-ruby.yml` (add the changelog entry to its notes if you like).

### Later releases and withdrawing a bad one

- Bump `BartMachine::VERSION`, add the changelog entry, run the script, repeat the steps. Follow semantic versioning so that `~> 2.3`
  constraints behave.
- A version can be pushed once: "A gem version can not be published twice"
  ([RubyGems blog, 2015](https://blog.rubygems.org/2015/04/13/permadelete-on-yank.html)). This also holds after a yank (stated in a 2026
  RubyGems.org security advisory found by search, not read in full: not checked).
- Withdraw a bad release with yank:

  ```sh
  gem yank bartmachine -v 2.3.0                 # add --platform PLATFORM for a platform gem, --otp CODE for MFA
  ```

  Yanking removes the version from the index, so `gem install` no longer finds it, and deletes the gem file
  ([Removing a published gem](https://guides.rubygems.org/removing-a-published-gem/)). The guide names no time limit and no way to undo a yank
  (could not verify either). Projects with that version in a `Gemfile.lock` break, so publish the fixed version first, then yank.
- If something secret was pushed, yanking is not enough: change the secret, because mirrors and webhooks received the gem at once (same page).
- To drop the MFA requirement of the gem, publish a version with `rubygems_mfa_required` set to `"false"`; there is no reason to.
