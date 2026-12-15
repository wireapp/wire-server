# Post-quantum key package fixtures

One basic-credential key package per post-quantum cipher suite, plus its key
package ref, for both codepoint sets wire-server accepts:

- Wire's private-use codepoints 0xF001 to 0xF00B, which released core-crypto
  versions use;
- the codepoints from table 2 of draft-ietf-mls-pq-ciphersuites-07 (0x0010 to
  0x0017 and 0x0020 to 0x0022), which newer core-crypto versions use.

Files:

- `key_package_0xNN.mls`: the TLS-serialised `KeyPackage`
- `key_package_0xNN.ref`: the raw `KeyPackageRef` bytes

`NN` is the codepoint in hex without leading zeros (e.g. `key_package_0x10.mls`
for 0x0010, `key_package_0xf001.mls` for 0xF001), as the test builds the name
with `showHex`.

The client identity is
`b455a431-9db6-4404-86e7-6a3ebe73fcaf:3ae58155@mls.example.com`.

## Private-use codepoints (0xF001 to 0xF00B)

Generated with core-crypto 6f51a6d450ce8e271bbd35df66e73a4c8777bb29 (branch
`pq-mls-ciphersuites`, openmls rev 770733456132521ff13eb5212efcf56503f25a79),
which computed the refs as well.

## Draft-07 codepoints

Generated with mls-test-cli 0.16.0 (openmls
8145f8e70d884159c3cdf719d6f3856fa0596533, the revision core-crypto main uses):

```sh
mls-test-cli -s store init -c 0x00NN <client-id>
mls-test-cli -s store key-package create -c 0x00NN > key_package_0xNN.mls
mls-test-cli key-package ref - < key_package_0xNN.mls > key_package_0xNN.ref
```
