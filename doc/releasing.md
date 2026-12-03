# Publish a release

## Configure the repository

Complete this setup on GitHub before pushing the first release tag.

- Enable immutable releases in the repository settings. [GitHub's setup guide](https://docs.github.com/en/code-security/how-tos/secure-your-supply-chain/establish-provenance-and-integrity/prevent-release-changes)
- Create an active tag ruleset that includes the pattern `v[0-9]*`. Enable
  **Restrict updates** and **Restrict deletions**, and leave the bypass and
  exclusion lists empty. Keep it active from the time you push a release tag.
  Confirm the bypass list in GitHub's settings because read-only API responses
  can omit it.
  Set the Actions variable `RELEASE_TAG_RULESET_ID` to the ID shown in the
  ruleset URL. [GitHub's ruleset guide](https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-rulesets/creating-rulesets-for-a-repository)
- Set the Actions secret `RELEASE_SETTINGS_TOKEN` to a fine-grained personal
  access token scoped to this repository with read-only **Administration**
  permission. The workflow uses it to read the settings before publishing.

## Push a version tag

Once the workflow is on GitHub, tag the reviewed commit and push the tag.

```sh
git tag -a v0.1.0 -m 'Release v0.1.0'
git push origin v0.1.0
```

The [release workflow](../.github/workflows/release.yml) tests the tagged commit,
builds the binaries, and attaches the archive and checksum to a draft before
publishing. GitHub locks the tag and assets when it publishes the release.
Tags such as `v0.1.0-rc.1` publish as prereleases.
