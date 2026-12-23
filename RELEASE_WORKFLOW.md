# niori-pdf — Release and Distribution Workflow

Repository: https://github.com/ianikeev/niori-pdf

Initial target release: `v0.1.0`

## 1. Prepare the release

Before publishing:

1. Update the version consistently in `niori-pdf.el` and `Makefile`.
2. Review package metadata and Emacs minimum-version requirements.
3. Correct the MELPA recipe in `docs/niori-pdf.texi`.
4. Ensure `make dist` includes:
   - `LICENSE`
   - `THIRD-PARTY-NOTICES`
   - `LICENSES/`
   - Both Texinfo manuals (`docs/niori-pdf.texi` and
     `docs/niori-pdf-user-guide.texi`).
   - The User Guide illustration assets in
     `docs/niori-pdf-user-guide-images/`.
   - Both generated Info manuals (`niori-pdf.info` and
     `niori-pdf-user-guide.info`).
5. Review third-party copyright and licensing attribution.
6. Update README and release notes.

## 2. Test

Run from the repository root:

```sh
make clean
make check
```

This performs:

- Emacs byte compilation
- ERT tests
- Hyphenation-pattern consistency checks

Also test with the minimum supported Emacs version (27.1) and a current Emacs version.

Inspect compiler warnings and test failures. Do not release if checks fail.

## 3. Build the source distribution

```sh
make dist
```

This produces:

```text
niori-pdf-0.1.0.tar.gz
```

The Makefile cleans generated files, recompiles the library and builds both Info manuals before packaging.

Inspect the archive:

```sh
tar tzf niori-pdf-0.1.0.tar.gz
```

Verify that all required source, documentation and licensing files are present, and that `.elc` files are excluded.

## 4. Commit and sign the Git tag

Ensure the working tree is clean and all release changes have been committed.

Create a signed annotated tag:

```sh
git tag -s v0.1.0 -m "niori-pdf v0.1.0"
```

Verify it:

```sh
git verify-tag v0.1.0
```

Push the commit and tag:

```sh
git push origin main
git push origin v0.1.0
```

Use the appropriate branch if the release is prepared from a different branch.

## 5. Generate and sign checksums

Generate checksums for every downloadable release artifact:

```sh
sha256sum niori-pdf-0.1.0.tar.gz > SHA256SUMS
```

For multiple artifacts, list all of them in the same command.

Sign the checksum manifest using the established OpenPGP signing subkey:

```sh
gpg --armor --detach-sign \
    --output SHA256SUMS.asc \
    SHA256SUMS
```

Verify the signature locally:

```sh
gpg --verify SHA256SUMS.asc SHA256SUMS
```

Verify the checksums:

```sh
sha256sum --check SHA256SUMS
```

The release must include:

- `niori-pdf-0.1.0.tar.gz`
- `SHA256SUMS`
- `SHA256SUMS.asc`

Do not include the checksum manifest or its signature in the manifest itself.

Publish the public-key fingerprint and public-key links alongside the verification instructions. Users should authenticate the key independently through the project's website or keys.openpgp.org.

## 6. Publish GitHub Release

Open:

https://github.com/ianikeev/niori-pdf/releases

Create a release using the existing signed tag `v0.1.0`.

Include:

- Release title and version.
- Summary of new features and changes.
- Installation instructions.
- Known limitations, if any.
- Source archive.
- SHA256SUMS.
- SHA256SUMS.asc.

Do not rely exclusively on GitHub's automatically generated source archives.

## 7. Publish on MELPA

Repository: https://github.com/melpa/melpa

1. Fork MELPA.
2. Add `recipes/niori-pdf`.
3. Use this recipe:

```elisp
(niori-pdf
 :fetcher github
 :repo "ianikeev/niori-pdf")
```

4. Test the recipe and package build.
5. Submit a pull request.
6. Address review feedback.
7. Once merged, verify installation through MELPA:

```elisp
M-x package-refresh-contents
M-x package-install RET niori-pdf
```

Verify that all required Lisp modules and documentation are available in the installed package.

## 8. Future releases

For subsequent releases, repeat the process:

1. Update version metadata and changelog.
2. Run `make clean` and `make check`.
3. Commit changes.
4. Create and verify a signed annotated Git tag.
5. Push commit and tag.
6. Build the source archive from the tagged source.
7. Generate SHA-256 checksums.
8. Sign `SHA256SUMS` with the established OpenPGP signing subkey.
9. Verify signature and checksums.
10. Publish the GitHub Release with all artifacts.

Keep the same signing identity across releases. Never put the private signing key in GitHub Actions secrets.

## Security policy

Every official release must have:

- A signed Git tag.
- A SHA-256 checksum manifest.
- A detached OpenPGP signature of that manifest.
- A publicly verifiable signing-key fingerprint.

Build automation may perform testing and packaging, but release authorization and OpenPGP signing remain under the maintainer's control.
