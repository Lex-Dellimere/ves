# Where the test vectors come from

The files of Wycheproof are under the Apache License 2.0, and those of the Ascon team under CC0 1.0. The
files of NIST and the RFCs are published by NIST and the IETF.

## SHA-256, HMAC, HKDF and ChaCha20-Poly1305

- `nist/SHA256ShortMsg.rsp`, `SHA256LongMsg.rsp` and `HMAC.rsp` come unchanged from NIST's CAVP archives
  `shabytetestvectors.zip` and `hmactestvectors.zip`.
- `wycheproof/hmac_sha256_test.json`, `hkdf_sha256_test.json` and `chacha20_poly1305_test.json` come from
  `testvectors_v1` of `https://github.com/C2SP/wycheproof` at the commit in `wycheproof/COMMIT`.

## OSCORE

The values in `groups/oscore.lisp` are those of `https://www.rfc-editor.org/rfc/rfc8613.txt`, Appendix C.

## Models

`guards.lisp`, `random_source.lisp`, `links.lisp`, `space.lisp`, `files.lisp` and `boot.lisp` in `groups` hold small
models written from the standards. They use the ciphers and digests of OpenSSL.

## HMAC_DRBG

`nist/HMAC_DRBG_no_reseed.rsp`, `HMAC_DRBG_pr_false.rsp` and `HMAC_DRBG_pr_true.rsp` hold the SHA-256
sections of the three files named `HMAC_DRBG.rsp` in NIST's CAVP archive
`https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/drbg/drbgtestvectors.zip`,
fetched on 22 December 2026. The SHA-256 of the archive is
`5f7e5658ebd5b4e6785a7b12fa32333511d2acc2f2d9c5ae1ffa16b699377769`.

## LMS and HSS

`post_quantum/lms.json` is written by `post_quantum/pick_lms.lisp` from files fetched on 22 December 2026:

- The four SHA-256 cases and one SHAKE case of `https://www.rfc-editor.org/rfc/rfc8554.txt`, appendix F,
  and `https://www.rfc-editor.org/rfc/rfc9858.txt`, appendix A.
- `LMS-sigVer-1.0` and `LMS-sigVer-SP800-208` in `gen-val/json-files` of
  `https://github.com/usnistgov/ACVP-Server`, commit `3adf0837732eab0f801b387692b2db2166687208`.

## AES-GCM

`nist/gcmEncryptExtIV128.rsp`, `gcmEncryptExtIV256.rsp`, `gcmDecrypt128.rsp` and `gcmDecrypt256.rsp` are
written by `nist/pick_gcm.lisp` from the files of the same names in NIST's CAVP archive `gcmtestvectors.zip`.
They hold the parts with a nonce of 96 bits and a tag of 96 or 128 bits, unchanged. The SHA-256 of the archive
is
`f9fc479e134cde2980b3bb7cddbcb567b2cd96fd753835243ed067699f26a023`.

## AES-CMAC and AES-CCM

`wycheproof/aes_cmac_test.json` and `wycheproof/aes_ccm_test.json` come from `testvectors_v1` of
`https://github.com/C2SP/wycheproof` at the commit in `wycheproof/COMMIT`, fetched on 22 December 2026.

## SHA-512, SHA-384, SHA-3, SHAKE and cSHAKE128

All of these files are data that NIST publishes, fetched on 22 December 2026 where no other place is named.

- `nist/SHA512*.rsp` and `nist/SHA384*.rsp` come unchanged from `shabytetestvectors.zip`.
- `nist/SHA3_*.rsp` come unchanged from `sha-3bytetestvectors.zip`, with the SHA-256
  `cd07701af2e47f5cc889d642528b4bf11f8b6eb55797c7307a96828ed8d8fc8c`. `nist/SHAKE*.rsp` come unchanged from
  `shakebytetestvectors.zip`, with the SHA-256
  `debfebc3157b3ceea002b84ca38476420389a3bf7e97dc5f53ea4689a16de4c7`. Both archives are in
  `https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/sha3/`.
- `nist/SHA3Examples.rsp` and `nist/CSHAKE128Examples.rsp` are written by `nist/pick_sha_3_examples.lisp` from
  `SHA3-256_Msg0.pdf`, `SHA3-256_1600.pdf`, the same two for SHA3-512, `SHAKE128_Msg0.pdf`,
  `SHAKE128_Msg1600.pdf`, the same two for SHAKE256, `cSHAKE_samples.pdf` and `KMAC_samples.pdf` in
  `https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Standards-and-Guidelines/documents/examples/`.

## Ascon

- `ascon/LWC_*.txt` are the answer files of the Ascon team for SP 800-232, unchanged, from
  `https://github.com/ascon/ascon-c` at commit `446347f21b209f3921c65ece70027c366cbe1693`: the folders
  `crypto_aead/asconaead128`, `crypto_hash/asconhash256`, `crypto_hash/asconxof128` and
  `crypto_cxof/asconcxof128`.
- `nist/AsconSP800232.json` is written by `nist/pick_ascon.lisp` from the four folders `Ascon-*-SP800-232` in
  `gen-val/json-files` of `https://github.com/usnistgov/ACVP-Server`, commit
  `3adf0837732eab0f801b387692b2db2166687208`. It holds the cases whose parts are all whole bytes.
- The files `ascon128_test.json` and `ascon128a_test.json` of Wycheproof are for Ascon v1.2 and are not used.

## P-256

These files hold the P-256 sections of NIST's CAVP files, cut from its two archives:

- `nist/ECDSA_KeyPair_P256.rsp`, `ECDSA_PKV_P256.rsp`, `ECDSA_SigGen_P256.rsp` and
  `ECDSA_SigVer_P256.rsp` come from `186-4ecdsatestvectors.zip`.
- `nist/ECC_CDH_P256.txt` comes from `KAS_ECC_CDH_PrimitiveTest.txt` in `ecccdhtestvectors.zip`.

The files `wycheproof/ecdh_secp256r1_*.json` and `wycheproof/ecdsa_secp256r1_*.json` are whole, from the
commit named in `wycheproof/COMMIT`. The two RFC 6979 signatures in `groups/prime_curves/signatures.lisp`
come from its appendix A.2.5, `https://www.rfc-editor.org/rfc/rfc6979.txt`.

## X25519 and Ed25519

- `rfc_8032.txt` holds the five Ed25519 tests of section 7.1 of `https://www.rfc-editor.org/rfc/rfc8032.txt`,
  fetched on 22 December 2026. The numbers of `https://www.rfc-editor.org/rfc/rfc7748.txt`, sections 5.2 and
  6.1, stand in `groups/curves/exchange.lisp`.
- `wycheproof/x25519_test.json` and `wycheproof/ed25519_test.json` come from the
  commit in `wycheproof/COMMIT`.

## ML-KEM, ML-DSA and SLH-DSA

`ml_kem.json`, `ml_dsa.json` and `slh_dsa.json` in `post_quantum` are written by `pick_ml_kem.lisp`,
`pick_ml_dsa.lisp` and `pick_slh_dsa.lisp` beside them, from files fetched on 22 December 2026:

- `ML-KEM-keyGen-FIPS203`, `ML-KEM-encapDecap-FIPS203-tr1`, `ML-DSA-sigVer-FIPS204` and
  `SLH-DSA-sigVer-FIPS205-tr1` in `gen-val/json-files` of `https://github.com/usnistgov/ACVP-Server`, commit
  `3adf0837732eab0f801b387692b2db2166687208`.
- `mlkem_*_test.json` and `mldsa_*_verify_test.json` in `testvectors_v1` of
  `https://github.com/C2SP/wycheproof`, commit `cb2308fa39a7451e03405ef4796d62dc9924d82d`.

The groups also ask the `openssl` command, version 3.5, for cipher texts and signatures as they run.

## Drives, networks and boot stages

The vectors stand in the groups themselves, written by hand from these pages, which were read on 24 December 2026:

- `groups/storage.lisp`: sections 4.1, 4.3 and 4.6 of `https://www.rfc-editor.org/rfc/rfc3394.txt`, and appendix C of
  FIPS 197 read backwards. AES-XTS and other key wraps are compared with OpenSSL.
- `groups/network.lisp`: sections 2.1 to 2.4 and 2.6 of
  `https://www.ieee802.org/1/files/public/docs2011/bn-randall-test-vectors-0511-v1.pdf`, the MACsec vectors of the IEEE
  802.1 group.
- `groups/identity.lisp`: the values for inputs of zeros in `include/dice/known_test_values.h` of
  `https://github.com/google/open-dice`, branch `main`, under the Apache License 2.0.
