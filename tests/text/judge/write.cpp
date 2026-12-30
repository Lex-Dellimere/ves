// write.cpp: judges the text of floats. write 32 PROGRAM [first last]   every f32, block by block
//            write 64|33 PROGRAM count [seed]   random and hard values;   write 1NN PROGRAM count
//            steps of 1/2^NN
#include <atomic>
#include <charconv>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <sys/random.h>
#include <thread>
#include <unistd.h>
#include <vector>

static std::string layout(bool negative, const char *digits, int count, int point) {
    std::string s = negative ? "-" : "";
    std::string d(digits, count);
    if (point >= -3 && point <= 16) {
        if (point <= 0)
            return s + "0." + std::string(-point, '0') + d;
        if (point >= count)
            return s + d + std::string(point - count, '0') + ".0";
        return s + d.substr(0, point) + "." + d.substr(point);
    }
    s += d[0];
    if (count > 1)
        s += "." + d.substr(1);
    return s + "e" + std::to_string(point - 1);
}

template <class F> static std::string text(F x) {
    if (std::isnan(x))
        return "not a number";
    if (std::isinf(x))
        return x < 0 ? "-infinity" : "infinity";
    if (x == 0)
        return std::signbit(x) ? "-0.0" : "0.0";
    char b[64];
    auto r = std::to_chars(b, b + 64, std::fabs(x), std::chars_format::scientific);
    *r.ptr = 0;
    char d[32];
    int n = 0;
    char *p = b;
    for (; p < r.ptr && *p != 'e'; p++)
        if (*p != '.')
            d[n++] = *p;
    int e = atoi(p + 1);
    while (n > 1 && d[n - 1] == '0')
        n--;
    return layout(x < 0, d, n, e + 1);
}

// the shortest decimal within half a step of steps / 2^scale, by plain search with 128 bit whole
// numbers
static std::string steps_text(int64_t steps, int scale) {
    if (!steps)
        return "0.0";
    unsigned __int128 size = steps < 0 ? -(unsigned __int128)(__int128)steps : steps;
    uint64_t whole = (uint64_t)(size >> scale);
    unsigned __int128 rest = size & (((unsigned __int128)1 << scale) - 1),
                      one = (unsigned __int128)1 << scale;
    std::string w = std::to_string(whole), f;
    unsigned __int128 half = 1;
    bool odd = size & 1;
    if (rest)
        for (;;) {
            rest *= 10;
            half *= 10;
            int digit = (int)(rest >> scale);
            rest &= one - 1;
            unsigned __int128 above = one - rest;
            bool low = 2 * rest < half || (2 * rest == half && !odd),
                 high = 2 * above < half || (2 * above == half && !odd);
            bool up = high && (!low || rest > above || (rest == above && (digit & 1)));
            f += (char)('0' + digit + up);
            if (low || high)
                break;
        }
    std::string all = (whole ? w : "") + f;
    int point = whole ? (int)w.size() : 0;
    size_t z = 0;
    while (all[z] == '0')
        z++, point--;
    all = all.substr(z);
    while (all.size() > 1 && all.back() == '0')
        all.pop_back();
    return layout(steps < 0, all.data(), (int)all.size(), point);
}

static uint64_t mixed(uint64_t h, const std::string &s) {
    for (unsigned char c : s)
        h = (h ^ c) * 0x100000001B3u;
    return (h ^ s.size()) * 0x9E3779B97F4A7C15u;
}

static uint64_t seed;

static uint64_t next() {
    uint64_t z = seed += 0x9E3779B97F4A7C15u;
    z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9u;
    z = (z ^ (z >> 27)) * 0x94D049BB133111EBu;
    return z ^ (z >> 31);
}

template <class F, class U> static F as(U u) {
    F f;
    memcpy(&f, &u, sizeof f);
    return f;
}

int main(int argc, char **argv) {
    int kind = atoi(argv[1]);
    std::string program = argv[2];
    std::atomic<uint64_t> wrong{0};
    if (kind == 32) {
        int first = argc > 3 ? atoi(argv[3]) : 0, last = argc > 4 ? atoi(argv[4]) : 65535;
        std::atomic<int> next_part{first};
        std::vector<std::thread> t;
        for (int i = 0; i < 4; i++)
            t.emplace_back([&] {
                for (int part; (part = next_part.fetch_add(256)) <= last;) {
                    int n = std::min(256, last - part + 1);
                    FILE *f = popen(
                        (program + " 32 " + std::to_string(part) + " " + std::to_string(n)).c_str(),
                        "r");
                    for (int b = 0; b < n; b++) {
                        uint64_t got = 0, h = 0;
                        if (fread(&got, 8, 1, f) != 1) {
                            printf("block %d: no answer\n", part + b);
                            wrong++;
                            break;
                        }
                        for (uint32_t i = 0; i < 65536; i++)
                            h = mixed(h, text(as<float>((uint32_t)(part + b) << 16 | i)));
                        if (h != got) {
                            if (wrong++ < 5)
                                printf("block %d is wrong\n", part + b);
                        }
                    }
                    pclose(f);
                }
            });
        for (auto &x : t)
            x.join();
        printf("f32: %d blocks of 65536 texts, %lu blocks wrong\n", last - first + 1,
               (uint64_t)wrong);
        return wrong != 0;
    }
    uint64_t count = strtoull(argv[3], 0, 10);
    if (argc > 4)
        seed = strtoull(argv[4], 0, 10);
    else if (getentropy(&seed, 8))
        abort();
    uint64_t shown = seed, done = 0;
    int scale = kind - 100;
    while (done < count) {
        std::vector<uint64_t> in;
        if (done == 0 && kind == 64) {
            for (int e = 0; e < 2048; e++)
                for (int d = -2; d <= 2; d++)
                    in.push_back(((uint64_t)e << 52) + d);
            for (int k = -323; k <= 308; k++) {
                double x = strtod(("1e" + std::to_string(k)).c_str(), 0);
                uint64_t u;
                memcpy(&u, &x, 8);
                for (int d = -3; d <= 3; d++)
                    in.push_back(u + d);
                for (int m = 2; m < 10; m++) {
                    x = strtod((std::to_string(m) + "e" + std::to_string(k)).c_str(), 0);
                    memcpy(&u, &x, 8);
                    in.push_back(u);
                }
            }
            for (uint64_t i = 0; i < 2000; i++)
                in.push_back(i);
            uint64_t hard[] = {8887055249355788u, 5554409530847367u, 5554409530847368u};
            for (uint64_t c : hard)
                for (int q : {664, 668}) {
                    double x = std::ldexp((double)c, q);
                    uint64_t u;
                    memcpy(&u, &x, 8);
                    in.push_back(u);
                }
        }
        if (done == 0 && kind == 33)
            in.push_back(0);
        while (in.size() < 4u << 20 && done + in.size() < count) {
            uint64_t r = next(), v = r;
            if (kind == 64)
                switch (next() & 7) {
                case 0: {
                    double x = (double)(r % 1000000007) / 1000.0;
                    memcpy(&v, &x, 8);
                    break;
                }
                case 1: {
                    double x = (double)(r >> 11);
                    memcpy(&v, &x, 8);
                    break;
                }
                case 2: {
                    double x = (double)(r % 100000) * std::pow(10, (int)(next() % 40) - 20);
                    memcpy(&v, &x, 8);
                    break;
                }
                default:
                    break;
                }
            if (scale >= 0 && kind != 64) {
                int bits = next() % 64;
                v = r >> bits;
                if (next() & 1)
                    v = -v;
                if (scale == 15)
                    v = (int64_t)(int16_t)v;
                if (scale == 16 || scale == 31)
                    v = (int64_t)(int32_t)v;
            }
            in.push_back(v);
        }
        std::string a = std::string(getenv("TMPDIR") ? getenv("TMPDIR") : "/tmp") + "/w_" +
                        std::to_string(getpid()),
                    b = a + "o";
        FILE *f = fopen(a.c_str(), "w");
        fwrite(in.data(), 8, in.size(), f);
        fclose(f);
        if (system((program + " " + std::to_string(kind) + " < " + a + " > " + b).c_str()))
            printf("the program failed\n");
        std::vector<uint64_t> got(in.size() + 1);
        f = fopen(b.c_str(), "r");
        size_t n = fread(got.data(), 8, in.size() + 1, f);
        fclose(f);
        unlink(a.c_str());
        unlink(b.c_str());
        if (n != in.size()) {
            printf("%zu answers for %zu inputs\n", n, in.size());
            return 1;
        }
        std::atomic<size_t> at{0};
        std::vector<std::thread> t;
        for (int i = 0; i < 4; i++)
            t.emplace_back([&] {
                for (size_t p; (p = at.fetch_add(4096)) < in.size();)
                    for (size_t j = p; j < p + 4096 && j < in.size(); j++) {
                        std::string s = kind == 64   ? text(as<double>(in[j]))
                                        : kind == 33 ? text(as<float>((uint32_t)in[j]))
                                                     : steps_text((int64_t)in[j], scale);
                        if (mixed(0, s) != got[j] && wrong++ < 8)
                            printf("%016lx should give %s\n", in[j], s.c_str());
                    }
            });
        for (auto &x : t)
            x.join();
        done += in.size();
    }
    printf("kind %d: %lu texts, %lu wrong, seed %lu\n", kind, done, (uint64_t)wrong, shown);
    return wrong != 0;
}
