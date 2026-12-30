# Crypto

Hashes, ciphers, signatures, random numbers and signed boot for firmware, written in Ves for every target.
Nobody outside the project has audited it.

It comes with the compiler. Name a module with `use Crypto::` and its name. This program for a Pico 2 seals a reading
every second. It keeps the limit of its numbers in flash, so no number comes twice, also after a power cut. A device
takes its key from its own store.

```ves
use Crypto::ChaCha20Poly1305
use Crypto::Counters
use Crypto::Nonces

type Numbers: journal in flash version 1 {
    limit: u64 = 0
}

test_key: [u8; 32] = map(0..31, (index) -> wrap(index, u8))

keep_limit(change storage: Region, change numbers: Numbers, limit: u64) = bool {
    numbers.limit = limit

    when Numbers::commit(numbers, storage) {
        Kept -> true
        _ -> false
    }
}

make_counter(stored: u64) = Counters::Counter {
    when Counters::resume(stored, 64) {
        Some(counter) -> counter
        Nothing -> Counters::start_for_new_key(1, 64)
    }
}

reactor Station {
    owns storage: Region = flash
    var numbers: Numbers
    var counter: Counters::Counter

    on start {
        numbers = Numbers::recover(storage)
        counter = make_counter(numbers.limit)
    }

    on every 1s {
        number = when Counters::take_next(counter, (limit) -> keep_limit(storage, numbers, limit)) {
            Some(number) -> number
            Nothing -> ret
        }

        key = ChaCha20Poly1305::make_key(test_key)
        var reading: secret [u8; 1] = [21]
        nonce = Nonces::make_from_number([0, 0, 0, 1], number)
        seal = ChaCha20Poly1305::seal(key, nonce, "station 1", reading)
        sent = Nonces::read_number(seal.nonce)
        Log::info("message {sent} is sealed")
    }
}
```

- [Guide](../../docs/crypto.md): which module each kind of firmware needs, what it costs, and the known gaps
- [Reference](../../docs/crypto_reference.md): every public function
- [Examples](../../examples/crypto): firmware for an oven, a drive, a network card, a boot stage and more
- [License](../../LICENSE), and the [notice](NOTICE) for the gates of `parts/aes_box.ves`
