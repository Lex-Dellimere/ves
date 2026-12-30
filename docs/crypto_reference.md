# Reference of the crypto library

Written by `tests/crypto/reference.lisp` from the sources. The [guide](crypto.md) says which module
to choose. The building blocks in `Crypto::Parts` are left out, since a program has no need of them.

## AsconAEAD128

The sealed message Ascon-AEAD128 of NIST SP 800-232, with a tag of 16 bytes.

- `type Key: record`: A key for this cipher and no other.
- `type Seal: record`: What travels beside a sealed message.
- `make_key(bytes: secret [u8; 16]) = Key`: Makes a key from 16 secret bytes.
- `forget(take key: Key) = none`: Erases a key that is not wanted any more.
- `seal(key: Key, take nonce: Nonces::Nonce<16>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Seal`: Seals a message in place.
- `open(key: Key, seal: Seal, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = bool`: Opens a sealed message in place.

## AsconCXOF128

The function Ascon-CXOF128 of NIST SP 800-232, Ascon-XOF128 with a customization in front.

- `start(customization: [u8; ..1_073_741_824]) = AsconXOF128::Message ? length(customization) <= 256`: Starts a message that AsconXOF128 goes on with.

## AsconHash256

The hash Ascon-Hash256 of SP 800-232.

- `type Digest: [u8; 32]`: The 32 bytes a hash gives.
- `type Hasher: record`: A hash that is still taking bytes.
- `start() = Hasher`: Starts a hash.
- `clear(change hasher: Hasher) = none`: Drops all that a hash has taken and starts it again.
- `forget(take hasher: Hasher) = none`: Erases a hash that is not wanted any more.
- `add(change hasher: Hasher, message: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a hash.
- `renew(change hasher: Hasher) = secret Digest`: Gives the digest and starts a new hash in the same place.
- `finish(take hasher: Hasher) = secret Digest`: Ends a hash and gives its digest.
- `hash(message: secret [u8; ..1_073_741_824]) = secret Digest`: Hashes a whole message.

## AsconXOF128

The function Ascon-XOF128 of SP 800-232.

- `type Message: record`: A message that is still taking bytes.
- `type Stream: record`: The bytes that a message turns into.
- `start() = Message`: Starts a message.
- `start_from(sponge: AsconSponge::Sponge) = Message`: Starts a message with a sponge that has taken the customization of Ascon-CXOF128.
- `forget_message(take message: Message) = none`: Erases a message that is not wanted any more.
- `forget(take stream: Stream) = none`: Erases a stream that is not wanted any more.
- `add(change message: Message, bytes: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a message.
- `finish(take message: Message) = Stream`: Ends a message and gives its stream.
- `make_stream(bytes: secret [u8; ..1_073_741_824]) = Stream`: Gives the stream of a message that is at hand as a whole.
- `read(change stream: Stream, change filled: secret [u8; ..1_073_741_824]) = none`: Fills a list with the next bytes of a stream.

## BootManifest

The signed description of a firmware image, and the checks before the image may run.

- `mark: [u8; 4]`: The first four bytes of every manifest, VESB.
- `type Manifest: layout`: A manifest of 128 bytes, all signed.
- `type Policy: record`: What this device accepts.
- `type Signed: record`: A manifest whose signature is right.
- `type Current: record`: A signed manifest that is meant for this device and not too old.
- `type Reading: record`: An image that is still being hashed, by two hashers with the same bytes.
- `type Verified: record`: An image that passed every check.
- `type Start: record`: Where to jump, and the security version to store once Boot::entry has accepted the entry and the image has shown that it runs.
- `check_signature(bytes: [u8; 128], is_signed: ([u8; 128]) -> bool) = Maybe<Signed>`: Checks the signature over bytes that only the boot code can write.
- `check_policy(take signed: Signed, policy: Policy) = Maybe<Current>`: Checks that a signed manifest is meant for this device, fits its slot and is not too old.
- `read(take current: Current) = Reading`: Starts to read the image of a manifest.
- `stop(take reading: Reading) = none`: Gives up an image.
- `add(change reading: Reading, bytes: [u8; ..1_073_741_824]) = none`: Adds the next bytes of the image.
- `finish(take reading: Reading) = Maybe<Verified>`: Checks the digest and the size of the image.
- `make_start(take verified: Verified) = Start`: Ends the checks and says where to jump.

## CBOR

The part of CBOR, RFC 8949, that signed and sealed messages need, in the shortest form.

- `type Sheet: Bounded<u8, 128>`: A list of bytes that a message is written into.
- `add_number(change sheet: Bounded<u8, room>, value: u32) = none`: Adds a whole number.
- `add_negative(change sheet: Bounded<u8, room>, distance: u32) = none ? distance > 0`: Adds the negative number that lies distance below 0.
- `add_list(change sheet: Bounded<u8, room>, count: u16) = none`: Starts a list of count items, which follow one by one.
- `add_map(change sheet: Bounded<u8, room>, count: u16) = none`: Starts a map of count pairs.
- `add_bytes(change sheet: Bounded<u8, room>, bytes: [u8; ..1024]) = none`: Adds a string of bytes.
- `add_text(change sheet: Bounded<u8, room>, letters: [u8; ..1024]) = none`: Adds a text.
- `add_nothing(change sheet: Bounded<u8, 128>) = none`: Adds the value for nothing.

## CCM

The sealed message AES-CCM of NIST SP 800-38C.

- `type Key<key_size: usize>: record`: A key of 16 or 32 bytes for this cipher and no other.
- `type Seal<key_size: usize, t: usize>: record`: What travels beside a sealed message: a nonce of 7 to 13 bytes and a tag of 4, 8 or 16.
- `make_key(bytes: secret [u8; key_size]) = Key<key_size> ? length(bytes) == 16 or length(bytes) == 32`: Makes a key from 16 or 32 secret bytes.
- `forget(take key: Key<key_size>) = none`: Erases a key that is not wanted any more.
- `seal(key: Key<key_size>, take nonce: Nonces::Nonce<nonce_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Seal<nonce_size, 16> ? (length(nonce.bytes) >= 7 and (length(nonce.bytes) <= 12 or length(message) <= 65_535) and (length(nonce.bytes) <= 11 or length(message) <= 16_777_215))`: Seals a message in place with a tag of 16 bytes.
- `seal_with_8_byte_tag(key: Key<key_size>, take nonce: Nonces::Nonce<nonce_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Seal<nonce_size, 8> ? (length(nonce.bytes) >= 7 and (length(nonce.bytes) <= 12 or length(message) <= 65_535) and (length(nonce.bytes) <= 11 or length(message) <= 16_777_215))`: Seals a message in place with a tag of 8 bytes.
- `seal_with_4_byte_tag(key: Key<key_size>, take nonce: Nonces::Nonce<nonce_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Seal<nonce_size, 4> ? (length(nonce.bytes) >= 7 and (length(nonce.bytes) <= 12 or length(message) <= 65_535) and (length(nonce.bytes) <= 11 or length(message) <= 16_777_215))`: Seals a message in place with a tag of 4 bytes.
- `open(key: Key<key_size>, seal: Seal<nonce_size, tag_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = bool ? (length(seal.nonce) >= 7 and (length(seal.tag) == 4 or length(seal.tag) == 8 or length(seal.tag) == 16))`: Opens a sealed message in place.

## ChaCha20Poly1305

The sealed message ChaCha20-Poly1305 of RFC 8439.

- `type Key: record`: A key for this cipher and no other.
- `type Seal: record`: What travels beside a sealed message.
- `make_key(bytes: secret [u8; 32]) = Key`: Makes a key from 32 secret bytes.
- `forget(take key: Key) = none`: Erases a key that is not wanted any more.
- `seal(key: Key, take nonce: Nonces::Nonce<12>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Seal`: Seals a message in place.
- `open(key: Key, seal: Seal, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = bool`: Opens a sealed message in place.

## CMAC

The message code AES-CMAC of NIST SP 800-38B for keys of 16 and 32 bytes.

- `type TagSize: usize ? 3..16`: How many bytes of a code are sent.
- `type Key<key_size: usize>: record`: A key for this code and no other, with the size of the tags that are right under it.
- `type MAC: record`: A message code that is still taking bytes.
- `make_key(bytes: secret [u8; key_size], tag_size: TagSize) = Key<key_size> ? length(bytes) == 16 or length(bytes) == 32`: Makes a key from 16 or 32 secret bytes.
- `forget(take key: Key<key_size>) = none`: Erases a key that is not wanted any more.
- `drop(take mac: MAC) = none`: Erases a message code that is not wanted any more.
- `start() = MAC`: Starts a message code.
- `add(change mac: MAC, key: Key<key_size>, message: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a message code.
- `finish(take mac: MAC, key: Key<key_size>) = secret [u8; 16]`: Ends a message code and gives its 16 bytes.
- `finish_check(take mac: MAC, key: Key<key_size>, tag: [u8; ..16]) = bool`: Ends a message code and tells whether a tag is its beginning and has the size of the key.
- `make_code(key: Key<key_size>, message: secret [u8; ..1_073_741_824]) = secret [u8; 16]`: Gives the code of a whole message.
- `check_tag(key: Key<key_size>, message: secret [u8; ..1_073_741_824], tag: [u8; ..16]) = bool`: Tells whether a tag is the beginning of the code of a whole message and has the size of the key.

## Counters

Numbers that never repeat, also after a power cut, as NIST SP 800-38D and RFC 8613 describe.

- `type Step: u32 ? 1..0x0FFF_FFFF`: How many numbers one stored limit covers.
- `type First: u64 ? 0..1`: The first number under a key.
- `type Number: record`: A number that was given out once.
- `type Counter: record`: The one place that numbers come from.
- `retire(take counter: Counter) = none`: Ends a counter, when its key is erased.
- `start_for_new_key(first: First, step: Step) = Counter`: Starts the numbers of a key that was never used before, at 0 or 1.
- `start_for_new_clock(time: u64, step: Step) = Counter`: Starts the numbers of a key that was never used before at the time of a clock, for a protocol such as MAVLink that counts time.
- `resume(stored: u64, step: Step) = Maybe<Counter>`: Goes on after a reset from the limit that was stored last.
- `take_next_from(change counter: Counter, least: u64, largest_jump: u64, store: (u64) -> bool) = Maybe<Number>`: Gives the next number from least on, or Nothing when it is more than largest_jump ahead, none are left, or store could not keep the limit.
- `take_next(change counter: Counter, store: (u64) -> bool) = Maybe<Number>`: Gives the next number.
- `prepare(change counter: Counter, store: (u64) -> bool) = bool`: Stores a higher limit when fewer than half a step of numbers are left.
- `take_prepared(change counter: Counter) = Maybe<Number>`: Gives the next number without a look at flash, or Nothing when prepare has not kept up.
- `spend(take number: Number) = u64`: Ends a number and gives its value.

## CSHAKE128

The function cSHAKE128 of NIST SP 800-185, SHAKE128 with a name in front.

- `start(function_name: [u8; ..1_073_741_824], customization: [u8; ..1_073_741_824]) = SHAKE128::Message`: Starts a message that SHAKE128 goes on with.

## DER

The DER form of an ECDSA signature on P-256, of RFC 3279 section 2.2.3 and ITU-T X.690.

- `write(signature: [u8; 64]) = Bounded<u8, 72>`: Writes a signature of 64 bytes, r and s, as DER.
- `read(bytes: [u8; ..1_073_741_824]) = Maybe<[u8; 64]>`: Reads a DER signature as 64 bytes, r and s.

## DICE

Measured boot after the Open Profile for DICE.

- `type Mode: choice -> u8`: How a stage was started.
- `type Measured: record`: What one stage finds out about the next before it runs, and what its certificate says.
- `type Stage: record`: The two secrets of a running stage.
- `certificate_size: usize`: How many bytes a certificate has.
- `type Certificate: [u8; certificate_size]`: A certificate in CBOR, for a public key and the measurements behind it.
- `nothing_hidden: [u8; 64]`: The bytes of hidden for a device that has nothing to hide.
- `start(device_secret: secret [u8; 32]) = Stage`: Starts the first stage from the secret that only this device has, such as one in its fuses.
- `forget(take stage: Stage) = none`: Erases the secrets of a stage.
- `hand_over(take stage: Stage) = Secrets::Held<u8, 64>`: Ends a stage and gives its secrets, identity first, for the memory where the next image looks for them.
- `take_over(secrets: secret [u8; 64]) = Stage`: Goes on in the next image from the secrets that were handed over.
- `enter(take stage: Stage, measured: Measured, hidden: secret [u8; 64]) = Stage`: Ends a stage and gives the next one.
- `make_key(stage: Stage) = Ed25519::SigningKey`: Makes the signing key of a stage.
- `make_storage_root(stage: Stage) = HKDF::Root`: Makes a root for the keys of stored data, such as those of SealedFile.
- `make_name(public_key: [u8; 32]) = [u8; 40]`: Gives the name of a public key as 40 letters, the way certificates write it.
- `enter_with_certificate(take stage: Stage, measured: Measured, hidden: secret [u8; 64], change certificate: Certificate) = Maybe<Stage>`: Does what enter does, and signs a certificate for the next stage with the key of this one.

## ECDH

Key agreement on P-256 with the function ECC CDH of NIST SP 800-56A Rev.

- `type PrivateKey: record`: A secret scalar for key agreement and no other use.
- `type Shared: record`: x of the point that both sides reach, which is uneven and belongs in extract.
- `make_key(bytes: secret [u8; 32]) = Maybe<PrivateKey>`: Makes a key from 32 random bytes.
- `forget(take key: PrivateKey) = none`: Erases a key that is not wanted any more.
- `drop_shared(take shared: Shared) = none`: Erases a shared secret that is not wanted any more.
- `derive_public_key(key: PrivateKey) = Maybe<P256Keys::PublicKey>`: Gives the public key that belongs to a private one.
- `agree(key: PrivateKey, peer: P256Keys::PublicKey) = Maybe<Shared>`: Agrees on a secret with the owner of a public key.
- `extract(take shared: Shared, salt: secret [u8; ..1_073_741_824]) = HKDF::Root`: Ends a shared secret and gives the root that keys are derived from.

## ECDSA

Signatures on P-256 with SHA-256, ECDSA of FIPS 186-5 with the numbers of RFC 6979.

- `type SigningKey: record`: A secret scalar for signatures and no other use, with its public key.
- `type RandomBytes: record`: Secret random bytes for one signature.
- `make_key(bytes: secret [u8; 32]) = Maybe<SigningKey>`: Makes a key from 32 random bytes.
- `forget(take key: SigningKey) = none`: Erases a key that is not wanted any more.
- `make_random_bytes(bytes: secret [u8; 32]) = RandomBytes`: Makes the random bytes for one signature from 32 bytes that a random source gave.
- `forget_random(take random: RandomBytes) = none`: Erases random bytes that are not wanted any more.
- `verify(key: P256Keys::PublicKey, digest: SHA256::Digest, signature: [u8; 64]) = bool`: Tells whether the owner of a key signed a digest.
- `sign(key: SigningKey, digest: SHA256::Digest, take random: RandomBytes) = Maybe<[u8; 64]>`: Signs a digest with random bytes mixed in, and gives r and s as 64 bytes.
- `sign_without_random(key: SigningKey, digest: SHA256::Digest) = Maybe<[u8; 64]>`: Signs without random bytes, as RFC 6979 is written.

## Ed25519

The signature Ed25519 of RFC 8032.

- `type Signature: [u8; 64]`: R and then S, 32 bytes each.
- `type SigningKey: record`: A private key for signatures and nothing else.
- `type RandomBytes: record`: Secret random bytes for one signature.
- `type Check: record`: A signature under test whose message is still arriving.
- `forget(take key: SigningKey) = none`: Erases a signing key that is not wanted any more.
- `make_random_bytes(bytes: secret [u8; 32]) = RandomBytes`: Makes the random bytes for one signature from 32 bytes that a random source gave.
- `forget_random(take random: RandomBytes) = none`: Erases random bytes that are not wanted any more.
- `drop_check(take pending: Check) = none`: Ends a test that is not wanted any more.
- `make_key(seed: secret [u8; 32]) = SigningKey`: Makes a signing key from a seed of 32 secret bytes that a random source gave.
- `derive_public_key(key: SigningKey) = [u8; 32]`: Gives the public key that belongs to a signing key.
- `sign(key: SigningKey, message: secret [u8; ..1_073_741_824], take random: RandomBytes) = Maybe<Signature>`: Signs a message.
- `sign_without_random(key: SigningKey, message: secret [u8; ..1_073_741_824]) = Maybe<Signature>`: Signs without random bytes, as RFC 8032 is written.
- `start_check(verifier: [u8; 32], signature: [u8; ..1_073_741_824]) = Check`: Starts to test a signature whose message arrives in pieces.
- `add(change pending: Check, piece: secret [u8; ..1_073_741_824]) = none`: Adds the next piece of the message.
- `finish_check(take pending: Check) = bool`: Ends a test.
- `verify(verifier: [u8; 32], message: secret [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = bool`: Tells whether a signature is right for a message and a public key.

## GCM

The sealed message AES-GCM of NIST SP 800-38D, with a nonce of 12 bytes and tags of 12 or 16 bytes.

- `type Key<key_size: usize>: record`: A key of 16 or 32 bytes for this cipher and no other, with the size of the tags that open takes under it.
- `type Seal<tag_size: usize>: record`: What travels beside a sealed message, with a tag of 12 or 16 bytes.
- `make_key(bytes: secret [u8; key_size], tag_size: usize) = Key<key_size> ? ((length(bytes) == 16 or length(bytes) == 32) and (tag_size == 12 or tag_size == 16))`: Makes a key from 16 or 32 secret bytes.
- `forget(take key: Key<key_size>) = none`: Erases a key that is not wanted any more.
- `seal(key: Key<key_size>, take nonce: Nonces::Nonce<12>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Seal<16>`: Seals a message in place with a tag of 16 bytes.
- `seal_with_12_byte_tag(key: Key<key_size>, take nonce: Nonces::Nonce<12>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Seal<12>`: Seals a message in place with a tag of 12 bytes, for links that have no room for 16.
- `open(key: Key<key_size>, seal: Seal<tag_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = bool ? length(seal.tag) == 12 or length(seal.tag) == 16`: Opens a sealed message in place.

## HKDF

The key derivation HKDF of RFC 5869, over HMAC with SHA-256.

- `type Root: record`: An even key that other keys are made from.
- `forget(take root: Root) = none`: Erases a root that is not wanted any more.
- `make_root(bytes: secret [u8; 32]) = Root`: Makes a root from 32 secret bytes that are already even, such as a stored device key.
- `extract(salt: secret [u8; ..1_073_741_824], source: secret [u8; ..1_073_741_824]) = Root`: Turns an uneven secret, such as the result of a key exchange, into a root.
- `expand(root: Root, label: [u8; ..1_073_741_824], change filled: secret [u8; ..8160]) = none`: Fills a list with a key for one purpose, which the label names.

## HMAC

The message code HMAC of FIPS 198-1, over SHA-256.

- `type MAC: record`: A message code that is still taking bytes.
- `forget(take mac: MAC) = none`: Erases a message code that is not wanted any more.
- `type Key: record`: A key for message codes and no other use.
- `forget_key(take key: Key) = none`: Erases a key that is not wanted any more.
- `make_key(bytes: secret [u8; ..1_073_741_824]) = Key`: Makes a key from secret bytes.
- `start(key: Key) = MAC`: Starts a message code.
- `add(change mac: MAC, message: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a message code.
- `finish(take mac: MAC) = secret SHA256::Digest`: Ends a message code and gives its 32 bytes.
- `make_code(key: Key, message: secret [u8; ..1_073_741_824]) = secret SHA256::Digest`: Gives the code of a whole message.
- `is_right(key: Key, message: secret [u8; ..1_073_741_824], given: [u8; 32]) = bool`: Tells whether a code is right for a key and a message.

## HMACGenerator

The random generator HMAC_DRBG of NIST SP 800-90A Rev.

- `type Answered: u64 ? 0..0x1_0000_0000_0000`: How many requests a generator has answered since fresh entropy came in.
- `type Generator: record`: A seeded generator.
- `forget(take generator: Generator) = none`: Erases a generator that is not wanted any more.
- `instantiate(entropy: secret [u8; ..1_073_741_824], nonce: secret [u8; ..1_073_741_824], label: secret [u8; ..1_073_741_824]) = Generator ? length(entropy) >= 32 and length(nonce) >= 16`: Starts a generator from at least 32 bytes of entropy and a nonce of at least 16 bytes.
- `reseed(change generator: Generator, entropy: secret [u8; ..1_073_741_824], extra: secret [u8; ..1_073_741_824]) = none ? length(entropy) >= 32`: Mixes at least 32 bytes of fresh entropy into a generator.
- `generate(change generator: Generator, extra: secret [u8; ..1_073_741_824], change filled: secret [u8; ..65_536]) = bool`: Fills a list with random bytes.

## HSS

The check of HSS signatures of RFC 8554 and NIST SP 800-208, a chain of LMS trees.

- `type Verifier: record`: A check that is still taking the message.
- `forget(take verifier: Verifier) = none`: Ends a check with no answer.
- `start(key: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = Verifier`: Starts the check of a signature under a public key, and checks every tree above the last one.
- `add(change verifier: Verifier, message: [u8; ..1_073_741_824]) = none`: Adds bytes of the message.
- `finish(take verifier: Verifier, signature: [u8; ..1_073_741_824]) = bool`: Ends a check.
- `verify(key: [u8; ..1_073_741_824], message: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = bool`: Checks the signature of a whole message.

## KeyWrap

The key wrap AES-KW of RFC 3394 and NIST SP 800-38F, for keys that lie in flash under another key.

- `type Key<key_size: usize>: record`: A key of 16 or 32 bytes that wraps other keys and does nothing else.
- `make_key(bytes: secret [u8; key_size]) = Key<key_size> ? length(bytes) == 16 or length(bytes) == 32`: Makes a wrapping key from 16 or 32 secret bytes.
- `forget(take key: Key<key_size>) = none`: Erases a wrapping key that is not wanted any more.
- `wrap_secret(key: Key<key_size>, bytes: secret [u8; size]) = [u8; size + 8] ? size >= 16 and size <= 512 and size % 8 == 0`: Wraps a secret of 16 to 512 bytes, a multiple of 8.
- `unwrap_secret(key: Key<key_size>, wrapped: [u8; size]) = Maybe<Secrets::Held<u8, size - 8>> ? size >= 24 and size <= 520 and size % 8 == 0`: Unwraps a secret.

## LMS

The check of LMS signatures of RFC 8554 and NIST SP 800-208, with SHA-256.

- `type Verifier: record`: A check that is still taking the message.
- `forget(take verifier: Verifier) = none`: Ends a check with no answer.
- `make_refusal() = Verifier`: Gives a check that finish refuses, whatever the message is.
- `start(key: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = Verifier`: Starts the check of a signature under a public key.
- `start_with(key: LMSSets::Key, signature: [u8; ..1_073_741_824]) = Verifier`: Starts the check of a signature under a public key that has been read.
- `add(change verifier: Verifier, message: [u8; ..1_073_741_824]) = none`: Adds bytes of the message.
- `finish(take verifier: Verifier, signature: [u8; ..1_073_741_824]) = bool`: Ends a check.
- `verify(key: [u8; ..1_073_741_824], message: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = bool`: Checks the signature of a whole message.

## MACsec

Sealed Ethernet frames of IEEE 802.1AE, with AES-GCM and packet numbers of 32 bits.

- `added: usize`: How many bytes a frame grows by: 16 after its two addresses and 16 at its end.
- `type Frame: [u8; ..16_384]`: An Ethernet frame from its first address on, without the check sum of the wire.
- `type Channel: [u8; 8]`: The name of a sender: the 6 bytes of its address and the 2 bytes of its port.
- `type Association: u8 ? 0..3`: Which of the four keys of a channel a frame is under.
- `type Sender<key_size: usize>: record`: The side that sends under one key.
- `type Receiver<key_size: usize>: record`: The side that takes frames of one sender under one key.
- `type Data: record`: Where the data of an opened frame lies.
- `open_sender(channel: Channel, association: Association, key: secret [u8; key_size], step: Counters::Step) = Sender<key_size> ? length(key) == 16 or length(key) == 32`: Opens the sending side for a key that was never used before.
- `reopen_sender(channel: Channel, association: Association, key: secret [u8; key_size], step: Counters::Step, stored: u64) = Maybe<Sender<key_size>> ? length(key) == 16 or length(key) == 32`: Opens the sending side again after a reset, from the limit that was stored last.
- `open_receiver(channel: Channel, association: Association, key: secret [u8; key_size], last: u32) = Receiver<key_size> ? length(key) == 16 or length(key) == 32`: Opens the receiving side.
- `close_sender(take sender: Sender<key_size>) = none`: Ends the sending side and erases its key.
- `close_receiver(take receiver: Receiver<key_size>) = none`: Ends the receiving side and erases its key.
- `prepare(change sender: Sender<key_size>, store: (u64) -> bool) = bool`: Makes numbers ready for the next frames.
- `seal(change sender: Sender<key_size>, change frame: [u8; ..16_384]) = bool`: Encrypts and signs a frame in place.
- `sign(change sender: Sender<key_size>, change frame: [u8; ..16_384]) = bool`: Signs a frame in place and leaves its data readable.
- `read_association(frame: [u8; ..16_384]) = Maybe<Association>`: Tells which key a frame is under, so that the old and the next key both work during a change.
- `open(change receiver: Receiver<key_size>, change frame: [u8; ..16_384]) = Maybe<Data>`: Checks a frame and decrypts its data in place.

## MAVLinkSigning

Message signing of MAVLink 2 for links to drones.

- `longest_delay: u64`: How far a packet may be behind, one minute in steps of 10 microseconds.
- `type Key: record`: The key that both ends of a link share.
- `type Stream: record`: The latest time from one sender on one link.
- `type Memory: record`: What is known of up to 16 streams.
- `type Receiver: record`: What a receiver remembers.
- `type Verdict: choice -> u8`: What came of a packet.
- `make_key(bytes: secret [u8; 32]) = Key`: Makes a key from 32 secret bytes.
- `forget(take key: Key) = none`: Erases a key that is not wanted any more.
- `listen(newest: u64) = Receiver`: Starts a receiver from the newest time it had stored, or from 0.
- `read_newest(receiver: Receiver) = u64`: The newest time that came from anyone.
- `sign(key: Key, link: u8, take time: Counters::Number, packet: [u8; ..280]) = Maybe<[u8; 13]>`: Gives the 13 bytes to send after a whole packet whose third byte is 1.
- `judge(change receiver: Receiver, key: Key, now: u64, packet: [u8; ..280]) = Verdict`: Says whether a packet counts, and why it does not.
- `accept(change receiver: Receiver, key: Key, now: u64, packet: [u8; ..280]) = bool`: Tells whether a packet is signed with the key, newer than every packet of its stream, and at most a minute behind.

## MLDSA

The check of ML-DSA signatures of FIPS 204 for the sets 44, 65 and 87, with a context.

- `type Verifier: record`: A check that is still taking the message.
- `forget(take verifier: Verifier) = none`: Ends a check with no answer.
- `start(level: MLDSASets::Level, key: [u8; ..1_073_741_824], context: [u8; ..1_073_741_824]) = Verifier`: Starts the check of a signature under a public key.
- `add(change verifier: Verifier, message: [u8; ..1_073_741_824]) = none`: Adds bytes of the message.
- `finish(take verifier: Verifier, key: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = bool`: Ends a check.
- `verify(level: MLDSASets::Level, key: [u8; ..1_073_741_824], message: [u8; ..1_073_741_824], context: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = bool`: Checks the signature of a whole message.

## MLDSASets

The parameter sets, keys and signatures of ML-DSA, from FIPS 204 sections 4 and 7.

- `type Level: record`: The sizes of one parameter set.
- `level_44: Level`: ML-DSA-44, with public keys of 1312 bytes and signatures of 2420.
- `level_65: Level`: ML-DSA-65, with public keys of 1952 bytes and signatures of 3309.
- `level_87: Level`: ML-DSA-87, with public keys of 2592 bytes and signatures of 4627.
- `count_key_bytes(level: Level) = usize`: Gives the number of bytes of a public key.
- `find_hints(level: Level) = usize`: Gives where the hints of a signature start.
- `count_signature_bytes(level: Level) = usize`: Gives the number of bytes of a signature.
- `load_key(change polynomial: [MLDSAField::Coefficient; 256], key: [u8; ..1_073_741_824], row: usize) = bool ? row <= 7`: Reads one polynomial of a public key, whose coefficients have 10 bits.
- `load_response(change polynomial: [MLDSAField::Coefficient; 256], signature: [u8; ..1_073_741_824], column: usize, level: Level) = bool ? column <= 6`: Reads one polynomial of the response of a signature.

## MLKEM

The key encapsulation ML-KEM of FIPS 203 for the sets 512, 768 and 1024.

- `type RandomBytes: record`: Secret random bytes for one shared secret.
- `make_random_bytes(bytes: secret [u8; 32]) = RandomBytes`: Makes the random bytes for one shared secret from 32 bytes that a random source gave, and never from a text or a key.
- `forget_random(take random: RandomBytes) = none`: Erases random bytes that are not wanted any more.
- `encapsulate(level: MLKEMKeys::Level<rank, vector_bits, scalar_bits>, key: MLKEMKeys::PublicKey<rank>, take random: RandomBytes, change filled: [u8; ..1_073_741_824]) = Maybe<Secrets::Held<u8, 32>>`: Makes a shared secret and the cipher text that carries it.
- `decapsulate(level: MLKEMKeys::Level<rank, vector_bits, scalar_bits>, key: MLKEMKeys::SecretKey<rank>, sealed_bytes: [u8; ..1_073_741_824]) = Maybe<Secrets::Held<u8, 32>>`: Opens a cipher text and gives the shared secret.

## MLKEMKeys

The parameter sets and the keys of ML-KEM, FIPS 203 sections 7.1 to 7.3 and 8.

- `type RandomSeed: record`: The 64 secret random bytes of one key.
- `make_seed(bytes: secret [u8; 64]) = RandomSeed`: Makes the seed of one key from 64 bytes that a random source gave.
- `forget_seed(take seed: RandomSeed) = none`: Erases a seed that is not wanted any more.
- `type NoiseWidth: usize ? 2..3`: How far the first noise of a set reaches, eta 1 of the standard.
- `type Level<rank: usize, vector_bits: usize, scalar_bits: usize>: record`: A parameter set: rank polynomials in each vector, and the bits of a coefficient in the two parts of a cipher text.
- `level_512: Level<2, 10, 4>`: ML-KEM-512, with public keys of 800 bytes and cipher texts of 768.
- `level_768: Level<3, 10, 4>`: ML-KEM-768, with public keys of 1184 bytes and cipher texts of 1088.
- `level_1024: Level<4, 11, 5>`: ML-KEM-1024, with public keys of 1568 bytes and cipher texts of 1568.
- `type PublicKey<rank: usize>: record`: A public key that has passed the checks of FIPS 203 section 7.2.
- `type SecretKey<rank: usize>: record`: A secret key with its public key.
- `forget(take key: SecretKey<rank>) = none`: Erases a key that is not wanted any more.
- `hash_key(key: PublicKey<rank>) = [u8; 32]`: Gives the SHA3-256 of a public key.
- `generate(level: Level<rank, vector_bits, scalar_bits>, take seed: RandomSeed) = SecretKey<rank>`: Makes a key from 64 random bytes, the seeds d and z of the standard, which are used for one key.
- `read_public_key(level: Level<rank, vector_bits, scalar_bits>, bytes: [u8; ..1_073_741_824]) = Maybe<PublicKey<rank>>`: Checks and reads a public key.
- `read_secret_key(level: Level<rank, vector_bits, scalar_bits>, bytes: secret [u8; ..1_073_741_824]) = Maybe<SecretKey<rank>>`: Checks and reads a secret key in the long form of the standard.
- `write_public_key(key: PublicKey<rank>, change bytes: [u8; ..1_073_741_824]) = bool`: Writes a public key.

## Noise

The health tests of NIST SP 800-90B sections 4.3 and 4.4 for a physical noise source.

- `type BitQuality: u8 ? 1..10`: The entropy of one sample of a single bit, in tenths of a bit, as measured on the chip.
- `type WordQuality: u8 ? 1..8`: The entropy of one sample of several bits, in whole bits, as measured on the chip.
- `type Limits: record`: How often a sample may repeat before the source counts as broken, and the entropy that one sample counts for, in tenths of a bit.
- `type Health: record`: The tests of one source.
- `make_bit_limits(quality: BitQuality) = Limits`: Gives the limits for a source whose samples are single bits.
- `make_word_limits(quality: WordQuality) = Limits`: Gives the limits for a source whose samples have several bits.
- `start(limits: Limits) = Health`: Starts the tests of a source after a reset.
- `test(change health: Health, sample: secret u32) = bool`: Tests one raw sample.
- `is_healthy(health: Health) = bool`: Tells whether the source is past its start and has never failed.
- `is_broken(health: Health) = bool`: Tells whether the source has failed a test.

## Nonces

Numbers that are used once under a key.

- `type Nonce<size: usize>: record`: Bytes that no message under the same key has met before.
- `make_from_protocol(bytes: [u8; size]) = Nonce<size>`: Makes a nonce from bytes that a protocol lays out.
- `make_from_number(sender: [u8; 4], take number: Counters::Number) = Nonce<12>`: Makes a nonce from the 4 bytes that name the sender and a number that never repeats, the deterministic construction of NIST SP 800-38D section 8.2.1.
- `make_from_name(name: [u8; sender_size], take number: Counters::Number) = Nonce<sender_size + 8> ? length(name) <= 8`: Makes a nonce of another size from up to 8 bytes that name the sender and a number that never repeats.
- `read_number(nonce: [u8; 12]) = u64`: Reads the number back from the nonce of a message that has arrived, for Replay.
- `read_sender(nonce: [u8; 12]) = [u8; 4]`: Reads the 4 bytes that name the sender.
- `spend(take nonce: Nonce<size>) = [u8; size]`: Ends a nonce and gives its bytes.

## OSCORE

One side of an OSCORE link, RFC 8613: sealed requests and responses for CoAP.

- `type Link: record`: What one side keeps of a link.
- `type Asked: record`: A request that was sent.
- `type Request: record`: A request that arrived.
- `type Notice: record`: A response with a number of its own, as notifications have.
- `open(root: HKDF::Root, name: Bounded<u8, 7>, peer: Bounded<u8, 7>, group: Bounded<u8, 16>, step: Counters::Step) = Maybe<Link>`: Opens a link whose root was never used before.
- `reopen(root: HKDF::Root, name: Bounded<u8, 7>, peer: Bounded<u8, 7>, group: Bounded<u8, 16>, step: Counters::Step, stored: u64) = Maybe<Link>`: Opens a link again after a reset, from the limit that was stored last.
- `close(take link: Link) = none`: Ends a link and erases its keys.
- `ignore(take request: Request) = none`: Gives up a request without an answer.
- `prepare(change link: Link, store: (u64) -> bool) = bool`: Makes numbers ready for the next messages.
- `ask(change link: Link, change message: secret [u8; ..65_535]) = Maybe<Asked>`: Seals a request in place.
- `receive(change link: Link, number: OSCOREKeys::Number, change message: secret [u8; ..65_535], tag: [u8; 8]) = Maybe<Request>`: Opens a request in place.
- `prove(change link: Link, change request: Request) = none`: Takes a request as new after a reset, and every number below it as old.
- `answer(link: Link, take request: Request, change message: secret [u8; ..65_535]) = [u8; 8]`: Seals the one answer to a request in place, and gives the tag that follows it.
- `notify(change link: Link, request: OSCOREKeys::Number, change message: secret [u8; ..65_535]) = Maybe<Notice>`: Seals a response in place under a number of its own, for notifications and for answers after the first.
- `open_answer(link: Link, asked: Asked, change message: secret [u8; ..65_535], tag: [u8; 8]) = bool`: Opens the answer to a request in place.
- `open_notice(link: Link, change asked: Asked, notice: Notice, change message: secret [u8; ..65_535]) = bool`: Opens a notice for a request in place.

## OSCOREKeys

The keys, nonces and covered data of OSCORE, RFC 8613, with AES-CCM-16-64-128 and HKDF over SHA-256.

- `type Name: Bounded<u8, 7>`: The short name of one side, up to 7 bytes.
- `type Number: u64 ? 0..0xFF_FFFF_FFFF`: The number a sender puts into a message, up to 40 bits.
- `fill_key(root: HKDF::Root, name: Bounded<u8, 7>, group: Bounded<u8, 16>, change key: secret [u8; 16]) = none`: Writes the key that the side with this name sends under.
- `derive_common_bytes(root: HKDF::Root, group: Bounded<u8, 16>) = [u8; 13]`: Gives the bytes that every nonce of the link starts from.
- `make_nonce(common: [u8; 13], name: Bounded<u8, 7>, number: Number) = [u8; 13]`: Gives the nonce for a number that the side with this name has made, section 5.2.
- `shorten_number(number: Number) = Bounded<u8, 8>`: Gives a number in as few bytes as it needs, and in one byte for 0.
- `write_covered_data(name: Bounded<u8, 7>, number: Number) = Bounded<u8, 128>`: Gives the data that the tag covers beside the message, section 5.4.

## P256Keys

Public keys and secret scalars of P-256, in the encodings of SEC 1.

- `type PublicKey: record`: A point that lies on the curve and is not the point at infinity.
- `read(bytes: [u8; ..1_073_741_824]) = Maybe<PublicKey>`: Reads a public key of 65 bytes, or a compressed one of 33.
- `write(key: PublicKey) = [u8; 65]`: Writes a public key as 65 bytes: a 4, x and y.
- `write_short(key: PublicKey) = [u8; 33]`: Writes a public key as 33 bytes: a 2 for an even y or a 3 for an odd one, and x.
- `read_scalar(change scalar: secret [u32; 8], bytes: secret [u8; ..1_073_741_824]) = bool ? length(bytes) == 32`: Reads a secret scalar and tells whether it lies in 1..order - 1.
- `derive_public_key(scalar: secret [u32; 8]) = Maybe<PublicKey>`: Gives the public key of a scalar.

## Random

Random bytes from a tested noise source and HMAC_DRBG, as NIST SP 800-90C builds them.

- `type Collector: record`: Gathers samples of one noise source until two seeds are ready.
- `type Source: record`: The source of random bytes for a program.
- `listen(limits: Noise::Limits) = Collector`: Starts to gather after a reset.
- `stop(take collector: Collector) = none`: Erases what was gathered.
- `gather(change collector: Collector, sample: secret u32) = bool`: Takes one raw sample.
- `open(change collector: Collector, label: [u8; ..1_073_741_824]) = Maybe<Source>`: Opens a source, or gives Nothing until two seeds are ready and the source is healthy.
- `close(take source: Source) = none`: Erases a source that is not wanted any more.
- `refresh(change source: Source, change collector: Collector) = bool`: Mixes new seeds into a source.
- `fill(change source: Source, change bytes: secret [u8; ..16_384]) = bool`: Fills a list with random bytes.

## Replay

Refuses messages that were received before.

- `type Window: record`: Remembers the 64 newest numbers, so messages may arrive out of order, as RFC 9147 allows.
- `type Rising: record`: Takes only rising numbers with a limit on the step, as CCSDS 355.0-B-2 does.
- `start() = Window`: Starts a window for a key that was never used before.
- `resume(highest: u64) = Window`: Starts a window after a reset.
- `forget_below(change window: Window, highest: u64) = none`: Counts every number up to highest as old, also those that never came.
- `close(take window: Window) = none`: Ends a window.
- `follow(last: u64, largest_step: u64) = Rising`: Takes numbers above last, by at most largest_step.
- `stop(take rising: Rising) = none`: Ends the watch over rising numbers.
- `would_accept(window: Window, number: u64) = bool`: Tells whether accept would take a number, and changes nothing.
- `accept(change window: Window, number: u64) = bool`: Marks a number as received.
- `would_accept_next(rising: Rising, number: u64) = bool`: Tells whether accept_next would take a number, and changes nothing.
- `accept_next(change rising: Rising, number: u64) = bool`: Marks a number as received.

## SDLSCommands

Signed telecommand frames of CCSDS 355.0-B-2 Annex E2, with AES-256 CMAC.

- `added: usize`: How many bytes a frame grows by.
- `type Sender: record`: The side that sends commands.
- `type Receiver: record`: The side that takes commands.
- `open_sender(index: SDLSHeader::Index, key: secret [u8; 32], step: Counters::Step) = Sender`: Opens the sending side for a key that was never used before.
- `reopen_sender(index: SDLSHeader::Index, key: secret [u8; 32], step: Counters::Step, stored: u64) = Maybe<Sender>`: Opens the sending side again after a reset, from the limit that was stored last.
- `open_receiver(index: SDLSHeader::Index, key: secret [u8; 32], last: u32, largest_step: u32) = Receiver`: Opens the receiving side.
- `close_sender(take sender: Sender) = none`: Ends the sending side and erases its key.
- `close_receiver(take receiver: Receiver) = none`: Ends the receiving side and erases its key.
- `prepare(change sender: Sender, store: (u64) -> bool) = bool`: Makes numbers ready for the next frames.
- `sign(change sender: Sender, header: SDLSHeader::Header, change frame: [u8; ..2048]) = bool`: Signs a frame in place, with 6 bytes of room before its data and 16 after.
- `accept(change receiver: Receiver, header: SDLSHeader::Header, frame: [u8; ..2048]) = bool`: Tells whether a frame is signed with the key and newer than every frame before.
- `read_newest(receiver: Receiver) = u32`: Gives the newest number that was accepted, to be stored.

## SDLSHeader

The header of a secured CCSDS frame, and which of its bits the code covers.

- `type Index: u16 ? 1..65534`: The number that names a link's keys and rules.
- `type Header: record`: The size of a frame's own header in bytes, and the bits of it that the code covers.
- `make_command_header(has_segment: bool) = Header`: Gives the header of a telecommand frame.
- `make_telemetry_header() = Header`: Gives the header of a telemetry frame.
- `cover(header: Header, more: [u8; 12]) = Header`: Lets the code cover more bits, such as those of the spacecraft.
- `read_covered_byte(header: Header, frame: [u8; ..2048], at: usize) = u8 ? length(frame) >= 12`: Gives a byte of the header as the code sees it, and 0 past its end.
- `read_index(header: Header, frame: [u8; ..2048]) = u16 ? length(frame) >= 14`: Reads the number that names the link, which stands right after the header.

## SDLSTelemetry

Encrypted telemetry frames of CCSDS 355.0-B-2 Annex E1, with AES-256 GCM.

- `added: usize`: How many bytes a frame grows by.
- `type Sender: record`: The side that sends telemetry.
- `type Receiver: record`: The side that takes telemetry.
- `open_sender(index: SDLSHeader::Index, key: secret [u8; 32], name: [u8; 4], step: Counters::Step) = Sender`: Opens the sending side for a key that was never used before.
- `reopen_sender(index: SDLSHeader::Index, key: secret [u8; 32], name: [u8; 4], step: Counters::Step, stored: u64) = Maybe<Sender>`: Opens the sending side again after a reset, from the limit that was stored last.
- `open_receiver(index: SDLSHeader::Index, key: secret [u8; 32], name: [u8; 4], last: u64, largest_step: u64) = Receiver`: Opens the receiving side.
- `close_sender(take sender: Sender) = none`: Ends the sending side and erases its key.
- `close_receiver(take receiver: Receiver) = none`: Ends the receiving side and erases its key.
- `prepare(change sender: Sender, store: (u64) -> bool) = bool`: Makes numbers ready for the next frames.
- `seal(change sender: Sender, header: SDLSHeader::Header, change frame: [u8; ..2048]) = bool`: Encrypts and signs a frame in place, with 14 bytes of room before its data and 16 after.
- `open(change receiver: Receiver, header: SDLSHeader::Header, change frame: [u8; ..2048]) = bool`: Checks a frame and decrypts its data in place.

## SealedFile

Seals a file in chunks with STREAM of Hoang and others, CRYPTO 2015, over ChaCha20-Poly1305.

- `type Name: [u8; 12]`: The bytes that stand in front of a file and give it its key.
- `type Writer: record`: A file that is being sealed.
- `type Reader: record`: A file that is being opened.
- `drop_writer(take writer: Writer) = none`: Gives up a file that is being sealed.
- `drop_reader(take reader: Reader) = none`: Gives up a file that is being opened.
- `create(root: HKDF::Root, take number: Nonces::Nonce<12>) = Writer`: Starts to seal a file.
- `open(root: HKDF::Root, name: Name) = Reader`: Starts to open the file with this name.
- `write(change writer: Writer, change chunk: secret [u8; ..1_073_741_824]) = Maybe<[u8; 16]>`: Seals the next chunk in place and gives the tag to store beside it.
- `write_last(take writer: Writer, change chunk: secret [u8; ..1_073_741_824]) = [u8; 16]`: Seals the last chunk in place, which may be empty, and gives its tag.
- `read(change reader: Reader, change chunk: secret [u8; ..1_073_741_824], tag: [u8; 16]) = bool`: Opens the next chunk in place.
- `read_last(take reader: Reader, change chunk: secret [u8; ..1_073_741_824], tag: [u8; 16]) = bool`: Opens the last chunk in place.

## Secrets

Secret bytes that are erased on every path, and work on them in constant time.

- `type Held<T, size: usize>: record`: A list of secrets with one owner.
- `erase(take held: Held<T, size>) = none`: Writes zeros over held secrets and ends them.
- `is_equal(one: secret [u8; ..1_073_741_824], two: secret [u8; ..1_073_741_824]) = bool`: Tells whether two lists hold the same bytes.
- `make_mask(chosen: secret bool) = secret u32`: Gives a word of ones for true and of zeros for false.

## SHA256

The SHA-256 hash of FIPS 180-4.

- `type Digest: [u8; 32]`: The 32 bytes a hash gives.
- `type Hasher: record`: A hash that is still taking bytes.
- `start() = Hasher`: Starts a hash.
- `type Prefix: record`: The state of a hash after a first block of 64 bytes.
- `drop_prefix(take prefix: Prefix) = none`: Erases a prefix that is not wanted any more.
- `make_prefix(block: secret [u8; 64]) = Prefix`: Takes the first block of many hashes.
- `start_after(prefix: Prefix) = Hasher`: Starts a hash that has taken the block of a prefix.
- `start_copy(hasher: Hasher) = Hasher`: Starts a second hash that has taken the same bytes.
- `restart_after(change hasher: Hasher, prefix: Prefix) = none`: Drops all that a hash has taken and starts it again after the block of a prefix.
- `clear(change hasher: Hasher) = none`: Drops all that a hash has taken and starts it again.
- `forget(take hasher: Hasher) = none`: Erases a hash that is not wanted any more.
- `add(change hasher: Hasher, message: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a hash.
- `renew(change hasher: Hasher) = secret Digest`: Gives the digest and starts a new hash in the same place.
- `finish(take hasher: Hasher) = secret Digest`: Ends a hash and gives its digest.
- `hash(message: secret [u8; ..1_073_741_824]) = secret Digest`: Hashes a whole message.

## SHA3

The SHA3-256 and SHA3-512 hashes of FIPS 202.

- `type Hasher<digest_size: usize>: record`: A hash that is still taking bytes and will give n of them.
- `start_256() = Hasher<32>`: Starts a SHA3-256 hash.
- `start_512() = Hasher<64>`: Starts a SHA3-512 hash.
- `clear(change hasher: Hasher<digest_size>) = none`: Drops all that a hash has taken and starts it again.
- `forget(take hasher: Hasher<digest_size>) = none`: Erases a hash that is not wanted any more.
- `add(change hasher: Hasher<digest_size>, message: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a hash.
- `renew(change hasher: Hasher<digest_size>) = secret [u8; digest_size]`: Gives the digest and starts a new hash in the same place.
- `finish(take hasher: Hasher<digest_size>) = secret [u8; digest_size]`: Ends a hash and gives its digest.
- `hash_256(message: secret [u8; ..1_073_741_824]) = secret [u8; 32]`: Gives the SHA3-256 hash of a whole message.
- `hash_512(message: secret [u8; ..1_073_741_824]) = secret [u8; 64]`: Gives the SHA3-512 hash of a whole message.

## SHA384

The SHA-384 hash of FIPS 180-4.

- `type Digest: [u8; 48]`: The 48 bytes a hash gives.
- `type Hasher: record`: A hash that is still taking bytes.
- `start() = Hasher`: Starts a hash.
- `clear(change hasher: Hasher) = none`: Drops all that a hash has taken and starts it again.
- `forget(take hasher: Hasher) = none`: Erases a hash that is not wanted any more.
- `add(change hasher: Hasher, message: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a hash.
- `renew(change hasher: Hasher) = secret Digest`: Gives the digest and starts a new hash in the same place.
- `finish(take hasher: Hasher) = secret Digest`: Ends a hash and gives its digest.
- `hash(message: secret [u8; ..1_073_741_824]) = secret Digest`: Hashes a whole message.

## SHA512

The SHA-512 hash of FIPS 180-4.

- `type Digest: [u8; 64]`: The 64 bytes a hash gives.
- `type Hasher: record`: A hash that is still taking bytes.
- `start() = Hasher`: Starts a hash.
- `clear(change hasher: Hasher) = none`: Drops all that a hash has taken and starts it again.
- `forget(take hasher: Hasher) = none`: Erases a hash that is not wanted any more.
- `add(change hasher: Hasher, message: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a hash.
- `renew(change hasher: Hasher) = secret Digest`: Gives the digest and starts a new hash in the same place.
- `finish(take hasher: Hasher) = secret Digest`: Ends a hash and gives its digest.
- `hash(message: secret [u8; ..1_073_741_824]) = secret Digest`: Hashes a whole message.

## SHAKE128

The function SHAKE128 of FIPS 202.

- `type Message: record`: A message that is still taking bytes.
- `type Stream: record`: The bytes that a message turns into.
- `start() = Message`: Starts a message.
- `start_from(sponge: Sponge::Sponge) = Message`: Starts a message with a sponge that has taken the block of cSHAKE128.
- `forget_message(take message: Message) = none`: Erases a message that is not wanted any more.
- `forget(take stream: Stream) = none`: Erases a stream that is not wanted any more.
- `add(change message: Message, bytes: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a message.
- `finish(take message: Message) = Stream`: Ends a message and gives its stream.
- `make_stream(bytes: secret [u8; ..1_073_741_824]) = Stream`: Gives the stream of a message that is at hand as a whole.
- `read(change stream: Stream, change filled: secret [u8; ..1_073_741_824]) = none`: Fills a list with the next bytes of a stream.

## SHAKE256

The function SHAKE256 of FIPS 202.

- `type Message: record`: A message that is still taking bytes.
- `type Stream: record`: The bytes that a message turns into.
- `start() = Message`: Starts a message.
- `forget_message(take message: Message) = none`: Erases a message that is not wanted any more.
- `forget(take stream: Stream) = none`: Erases a stream that is not wanted any more.
- `add(change message: Message, bytes: secret [u8; ..1_073_741_824]) = none`: Adds bytes to a message.
- `finish(take message: Message) = Stream`: Ends a message and gives its stream.
- `make_stream(bytes: secret [u8; ..1_073_741_824]) = Stream`: Gives the stream of a message that is at hand as a whole.
- `read(change stream: Stream, change filled: secret [u8; ..1_073_741_824]) = none`: Fills a list with the next bytes of a stream.

## SLHDSA

The check of SLH-DSA signatures of FIPS 205 with SHA2 and a context.

- `type Verifier: record`: A check that is still taking the message.
- `forget(take verifier: Verifier) = none`: Ends a check with no answer.
- `start(shape: SLHDSASets::Shape, key: [u8; ..1_073_741_824], context: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = Verifier`: Starts the check of a signature under a public key.
- `add(change verifier: Verifier, message: [u8; ..1_073_741_824]) = none`: Adds bytes of the message.
- `finish(take verifier: Verifier, signature: [u8; ..1_073_741_824]) = bool`: Ends a check.
- `verify(shape: SLHDSASets::Shape, key: [u8; ..1_073_741_824], message: [u8; ..1_073_741_824], context: [u8; ..1_073_741_824], signature: [u8; ..1_073_741_824]) = bool`: Checks the signature of a whole message.

## SLHDSASets

The parameter sets of SLH-DSA with SHA2, from table 2 of FIPS 205.

- `type Shape: record`: One parameter set.
- `type CheckDigits: u32 ? 1..8`: How many digits a checksum has.
- `sha2_128s: Shape`: SLH-DSA-SHA2-128s, with signatures of 7856 bytes.
- `sha2_128f: Shape`: SLH-DSA-SHA2-128f, with signatures of 17088 bytes.
- `sha2_192s: Shape`: SLH-DSA-SHA2-192s, with signatures of 16224 bytes.
- `sha2_192f: Shape`: SLH-DSA-SHA2-192f, with signatures of 35664 bytes.
- `sha2_256s: Shape`: SLH-DSA-SHA2-256s, with signatures of 29792 bytes.
- `sha2_256f: Shape`: SLH-DSA-SHA2-256f, with signatures of 49856 bytes.
- `count_hash_digits(shape: Shape) = u32`: Gives how many digits of width bits the hash that a one time key signs has.
- `find_largest_digit(shape: Shape) = u32`: Gives the largest value of a digit.
- `count_check_digits(shape: Shape) = CheckDigits`: Gives how many digits the largest checksum of those digits has.
- `count_leaf_bytes(shape: Shape) = u32`: Gives the bytes of a digest that choose the leaves of the small trees.
- `count_tree_bits(shape: Shape) = u32`: Gives the bits that choose a tree of the lowest layer.
- `count_tree_bytes(shape: Shape) = u32`: Gives the bytes of a digest that choose a tree of the lowest layer.
- `count_signature_bytes(shape: Shape) = usize`: Gives the number of bytes of a signature.

## X25519

The key exchange X25519 of RFC 7748.

- `type PrivateKey: record`: A private key for this exchange and no other.
- `type SharedSecret: record`: What both sides know after an exchange.
- `make_key(bytes: secret [u8; 32]) = PrivateKey`: Makes a private key from 32 secret bytes that a random source gave.
- `forget(take key: PrivateKey) = none`: Erases a private key that is not wanted any more.
- `forget_shared(take shared: SharedSecret) = none`: Erases a shared secret that is not wanted any more.
- `derive_public_key(key: PrivateKey) = [u8; 32]`: Gives the public key that belongs to a private key.
- `agree(key: PrivateKey, theirs: [u8; 32]) = Maybe<SharedSecret>`: Gives what this side shares with the owner of the public key theirs.
- `extract_root(take shared: SharedSecret, salt: [u8; ..1_073_741_824]) = HKDF::Root`: Ends a shared secret and gives the root that HKDF::expand makes keys from.

## XTS

The sector encryption XTS-AES of IEEE 1619 and NIST SP 800-38E, for whole blocks of 16 bytes.

- `type Key<key_size: usize>: record`: A pair of keys for sectors and no other use.
- `type Sector: [u8; ..16_777_216]`: A sector, with the 2^20 blocks that both standards allow at most.
- `make_key(data: secret [u8; key_size], place: secret [u8; key_size]) = Maybe<Key<key_size>> ? length(data) == 16 or length(data) == 32`: Makes a key from two secrets of 16 or 32 bytes.
- `forget(take key: Key<key_size>) = none`: Erases a key that is not wanted any more.
- `encrypt(key: Key<key_size>, number: u64, change sector: secret [u8; ..16_777_216]) = none ? length(sector) % 16 == 0 and length(sector) >= 16`: Encrypts a sector in place.
- `decrypt(key: Key<key_size>, number: u64, change sector: secret [u8; ..16_777_216]) = none ? length(sector) % 16 == 0 and length(sector) >= 16`: Decrypts a sector in place.

## Units::BlockCCM

AES-CCM of NIST SP 800-38C over a unit that encrypts one block at a time.

- `type TagSize: usize ? 4..16`: How many bytes a tag has.
- `type Work: choice -> u8`: Sealing changes the message in place.
- `is_short_enough(message: usize, nonce: usize) = bool`: Tells whether a message is short enough for the size of its nonce.
- `read_byte(block: secret [u32; 4], place: Place) = secret u8`: Gives the byte at a place of a block.
- `make_first_block(nonce: [u8; ..13]) = secret [u32; 4]`: Gives counter block 0 of a nonce.
- `make_tag(first: secret [u32; 4], extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824], work: Work, tag_size: TagSize, encrypt: (secret [u32; 4]) -> secret [u32; 4]) = secret [u8; 16]`: Gives the tag of a message, and seals it on the way when the work is Sealing.
- `apply(first: secret [u32; 4], change message: secret [u8; ..1_073_741_824], encrypt: (secret [u32; 4]) -> secret [u32; 4]) = none`: Turns a cipher text into its message, once its tag is known to be right.
- `erase(change message: secret [u8; ..1_073_741_824]) = none`: Writes zeros over a message that a unit left half done.

## Units::ESP32C6AES

AES-CCM of NIST SP 800-38C on the AES accelerator of the ESP32-C6.

- `type AES: layout`: The registers of the accelerator at 0x6008_8000.
- `type Key<key_size: usize>: record`: A key of 16 or 32 bytes for this unit.
- `make_key(bytes: secret [u8; key_size]) = Key<key_size> ? length(bytes) == 16 or length(bytes) == 32`: Makes a key from 16 or 32 secret bytes.
- `forget(take key: Key<key_size>) = none`: Erases a key that is not wanted any more.
- `start(change device: AES) = bool`: Clears what a fault or another program left in the unit.
- `seal(change device: AES, key: Key<key_size>, take nonce: Nonces::Nonce<nonce_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Maybe<CCM::Seal<nonce_size, 16>> ? (length(nonce.bytes) >= 7 and (length(nonce.bytes) <= 12 or length(message) <= 65_535) and (length(nonce.bytes) <= 11 or length(message) <= 16_777_215))`: Seals a message in place with a tag of 16 bytes.
- `seal_with_8_byte_tag(change device: AES, key: Key<key_size>, take nonce: Nonces::Nonce<nonce_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Maybe<CCM::Seal<nonce_size, 8>> ? (length(nonce.bytes) >= 7 and (length(nonce.bytes) <= 12 or length(message) <= 65_535) and (length(nonce.bytes) <= 11 or length(message) <= 16_777_215))`: Seals a message in place with a tag of 8 bytes, as seal does.
- `seal_with_4_byte_tag(change device: AES, key: Key<key_size>, take nonce: Nonces::Nonce<nonce_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = Maybe<CCM::Seal<nonce_size, 4>> ? (length(nonce.bytes) >= 7 and (length(nonce.bytes) <= 12 or length(message) <= 65_535) and (length(nonce.bytes) <= 11 or length(message) <= 16_777_215))`: Seals a message in place with a tag of 4 bytes, as seal does.
- `open(change device: AES, key: Key<key_size>, seal: CCM::Seal<nonce_size, tag_size>, extra: [u8; ..1_073_741_824], change message: secret [u8; ..1_073_741_824]) = bool ? length(seal.tag) == 4 or length(seal.tag) == 8 or length(seal.tag) == 16`: Opens a sealed message in place.
- `matches_software(change device: AES) = bool`: Seals one message with the unit and with the software, for use at start-up.

## Units::ESP32C6SHA

SHA-256 on the SHA accelerator of the ESP32-C6.

- `type SHA: layout`: The registers of the accelerator at 0x6008_9000.
- `type Hasher: record`: A hash that is still taking bytes.
- `forget(take hasher: Hasher) = none`: Erases a hash that is not wanted any more.
- `start(change device: SHA) = Hasher`: Starts a hash.
- `add(change device: SHA, change hasher: Hasher, message: secret [u8; ..1_073_741_824]) = bool`: Adds bytes to a hash.
- `renew(change device: SHA, change hasher: Hasher) = Maybe<secret SHA256::Digest>`: Gives the digest and starts a new hash in the same place.
- `finish(change device: SHA, take hasher: Hasher) = Maybe<secret SHA256::Digest>`: Ends a hash and gives its digest, or Nothing when the unit stalled.
- `hash(change device: SHA, message: secret [u8; ..1_073_741_824]) = Maybe<secret SHA256::Digest>`: Hashes a whole message.
- `matches_software(change device: SHA) = bool`: Hashes one message of two blocks with the unit and with the software, for use at start-up.

## Units::MessageBlocks

The bytes of a SHA-256 message in blocks of 64, with the ending of FIPS 180-4.

- `type Filling: record`: The bytes that do not fill a block yet, and how many the message has so far.
- `start() = Filling`: Starts a message.
- `clear(change filling: Filling) = none`: Erases the bytes and starts another message.
- `forget(take filling: Filling) = none`: Erases the bytes of a message that is not wanted any more.
- `fills_a_block(filling: Filling, size: usize) = bool`: Tells whether as many more bytes fill a block.
- `add(change filling: Filling, message: secret [u8; ..1_073_741_824], hash: (secret [u8; 64]) -> bool) = bool`: Adds bytes and gives each full block to a function.
- `end(change filling: Filling, hash: (secret [u8; 64]) -> bool) = bool`: Writes the ending of the message, which takes one block or two, and gives them to a function.

## Units::RP2350Noise

Raw noise from the ring oscillator of the RP2350, for Crypto::Random alone.

- `type TRNG: layout`: The registers of the noise source at 0x400F_0000.
- `type Distance: u32 ? 17..10_000`: The number of clock cycles between two bits.
- `type Setting: record`: Which of the four chains of inverters makes the noise, and the distance between two bits.
- `type Listener: record`: A noise source that runs.
- `start(take device: TRNG, setting: Setting) = Listener`: Takes the unit, resets it and starts the oscillator with the checks of the unit off.
- `stop(take listener: Listener) = TRNG`: Turns the oscillator off and gives the unit back, which then holds none of the noise.
- `sample(change listener: Listener) = Maybe<secret u32>`: Gives one raw bit, or Nothing when the unit stalled or repeated 192 bits.

## Units::RP2350SHA

SHA-256 on the accelerator of the RP2350.

- `type SHA: layout`: The registers of the accelerator at 0x400F_8000.
- `type Hasher: record`: A hash that is still taking bytes.
- `start(take device: SHA) = Hasher`: Takes the unit and starts a hash on it, in whatever state the unit is.
- `stop(take hasher: Hasher) = SHA`: Drops a hash and gives the unit back, which then holds nothing of the message.
- `add(change hasher: Hasher, message: secret [u8; ..1_073_741_824]) = bool`: Adds bytes to a hash.
- `renew(change hasher: Hasher) = Maybe<secret SHA256::Digest>`: Gives the digest and starts a new hash in the same place.
- `hash(change device: SHA, message: secret [u8; ..1_073_741_824]) = Maybe<secret SHA256::Digest>`: Hashes a whole message.
- `matches_software(change device: SHA) = bool`: Hashes one message of two blocks with the unit and with the software, for use at start-up.
