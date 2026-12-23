# Consumers

Verify a change against `dubinsky/site-publisher` and `opentorah/opentorah`.
A design change should leave those consumers simpler.
Both `includeBuild` this tree when the checkout is at the default path.
Do not publish to test them.

`./gradlew` here is only this library.
`cd` does not carry to the next command, so put it on the same line.
Do not run a consumer task from this checkout.

This library's gate is `./gradlew check`.
It runs the tests and `checkReadmeVersion`.

Do not add another XmlAst foreign tree.
The adapters are a closed compile-only boundary in `org.podval.xml.adapters`.

In the `dubinsky/site-publisher` checkout, run `./gradlew check`.
In the `opentorah/opentorah` checkout, run `./gradlew check`.

Generate sites from the `dubinsky/site-publisher` checkout.
The site list and the site-generation gate are in that repository's `AGENTS.md`.
Pass an absolute `--target-directory-name` so generation does not replace the site's `_site`.
CI uses `--treat-errors-as-warnings`.

```bash
./gradlew run --args='/path/to/source --log-level=WARN --treat-errors-as-warnings --target-directory-name=/tmp/xml-verify/name'
```
