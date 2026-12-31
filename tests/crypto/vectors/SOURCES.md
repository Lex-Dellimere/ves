# Where the test vectors come from

Each file holds a few cases of each kind from the published file of the same name, and the cases
themselves are unchanged. The files of Wycheproof are under the Apache License 2.0, and those of the
Ascon team under CC0 1.0. NIST and the IETF publish the rest. The groups ask OpenSSL and the models
in Lisp for more cases as they run.

| Files | Source |
|---|---|
| `nist/SHA*.rsp`, `HMAC*.rsp`, `gcm*.rsp`, `ECDSA_*.rsp`, `ECC_CDH_P256.txt` | NIST CAVP, `https://csrc.nist.gov/projects/cryptographic-algorithm-validation-program` |
| `nist/SHA3Examples.rsp`, `nist/CSHAKE128Examples.rsp` | NIST, `https://csrc.nist.gov/projects/cryptographic-standards-and-guidelines/example-values` |
| `nist/AsconSP800232.json` and the ACVP cases in `post_quantum` | `https://github.com/usnistgov/ACVP-Server`, commit `3adf0837732eab0f801b387692b2db2166687208` |
| `wycheproof` and the Wycheproof cases in `post_quantum` | `https://github.com/C2SP/wycheproof`, the commit in `wycheproof/COMMIT` |
| `ascon` | `https://github.com/ascon/ascon-c`, commit `446347f21b209f3921c65ece70027c366cbe1693` |
| `rfc_8032.txt` | RFC 8032, section 7.1 |
| The RFC cases in `post_quantum/lms.json` | RFC 8554, appendix F, and RFC 9858, appendix A |

Some vectors stand in the groups:

- `groups/oscore.lisp`: RFC 8613, appendix C.
- `groups/prime_curves/signatures.lisp`: RFC 6979, appendix A.2.5.
- `groups/curves/exchange.lisp`: RFC 7748, sections 5.2 and 6.1.
- `groups/storage.lisp`: RFC 3394, sections 4.1, 4.3 and 4.6, and FIPS 197, appendix C, read
  backwards.
- `groups/network.lisp`: the MACsec vectors of the IEEE 802.1 group,
  `https://www.ieee802.org/1/files/public/docs2011/bn-randall-test-vectors-0511-v1.pdf`.
- `groups/identity.lisp`: `include/dice/known_test_values.h` of
  `https://github.com/google/open-dice`, under the Apache License 2.0.
