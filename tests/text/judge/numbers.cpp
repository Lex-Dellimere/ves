// numbers.cpp: judges whole numbers, fixed point and their texts. numbers KIND PROGRAM count [seed]
// 8 every power of ten, 1 to_u64, 2 to_i64, 3 to_hexadecimal, 4 to_binary, 5 to_fixed32, 6
// to_fraction16, 7 to_fraction32, 11 to 19 the same way back, 15 and 16 f32 and f64
#include <charconv>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <gmpxx.h>
#include <string>
#include <sys/random.h>
#include <unistd.h>
#include <vector>
typedef std::string S;
static uint64_t seed;

static uint64_t next() {
    uint64_t z = seed += 0x9E3779B97F4A7C15u;
    z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9u;
    z = (z ^ (z >> 27)) * 0x94D049BB133111EBu;
    return z ^ (z >> 31);
}

struct Answer {
    uint64_t found, value;
};

static Answer none{0, 0};

static Answer whole(const S &s, int base, bool sign) {
    size_t i = 0;
    bool minus = false;
    if (sign && !s.empty() && (s[0] == '-' || s[0] == '+'))
        minus = s[0] == '-', i = 1;
    if (i == s.size())
        return none;
    S d = s.substr(i);
    for (char c : d) {
        int v = c >= '0' && c <= '9'   ? c - '0'
                : c >= 'a' && c <= 'f' ? c - 'a' + 10
                : c >= 'A' && c <= 'F' ? c - 'A' + 10
                                       : 99;
        if (v >= base)
            return none;
    }
    mpz_class x(d, base), most = (mpz_class(1) << (sign ? 63 : 64)) - (minus ? 0 : 1);
    if (x > most)
        return none;
    uint64_t u = 0;
    mpz_export(&u, 0, -1, 8, 0, 0, x.get_mpz_t());
    return {1, minus ? 0 - u : u};
}

static Answer fixed(const S &s, int scale, int bits) {
    size_t i = 0, n = s.size();
    bool minus = false;
    S d;
    long point = 0, power = 0;
    if (i < n && (s[i] == '+' || s[i] == '-'))
        minus = s[i++] == '-';
    while (i < n && isdigit(s[i]))
        d += s[i++];
    if (i < n && s[i] == '.') {
        i++;
        while (i < n && isdigit(s[i]))
            d += s[i++], point++;
    }
    if (d.empty())
        return none;
    if (i < n && (s[i] == 'e' || s[i] == 'E')) {
        bool small = false;
        i++;
        if (i < n && (s[i] == '+' || s[i] == '-'))
            small = s[i++] == '-';
        size_t b = i;
        while (i < n && isdigit(s[i]))
            power = std::min(power * 10 + (s[i++] - '0'), 1000000L);
        if (i == b)
            return none;
        if (small)
            power = -power;
    }
    if (i != n)
        return none;
    mpz_class x(d, 10);
    if (x == 0)
        return {1, 0};
    power -= point;
    if (power > 3000)
        return none;
    if (power < -6000)
        return {1, 0};
    mpz_class ten, over = 1;
    mpz_ui_pow_ui(ten.get_mpz_t(), 10, std::labs(power));
    x <<= scale;
    if (power >= 0)
        x *= ten;
    else
        over = ten;
    mpz_class q = x / over, r = 2 * (x % over);
    if (r > over || (r == over && mpz_odd_p(q.get_mpz_t())))
        q++;
    mpz_class most = (mpz_class(1) << (bits - 1)) - (minus ? 0 : 1);
    if (q > most)
        return none;
    int64_t v = (int64_t)q.get_ui();
    return {1, (uint64_t)(minus ? -v : v)};
}

static S layout(bool minus, const S &d, int point) {
    S s = minus ? "-" : "";
    int n = (int)d.size();
    if (point >= -3 && point <= 16)
        return point <= 0   ? s + "0." + S(-point, '0') + d
               : point >= n ? s + d + S(point - n, '0') + ".0"
                            : s + d.substr(0, point) + "." + d.substr(point);
    s += d[0];
    if (n > 1)
        s += "." + d.substr(1);
    return s + "e" + std::to_string(point - 1);
}

template <class F> static S floating(F x) {
    if (std::isnan(x))
        return "not a number";
    if (std::isinf(x))
        return x < 0 ? "-infinity" : "infinity";
    if (x == 0)
        return std::signbit(x) ? "-0.0" : "0.0";
    char b[64];
    *std::to_chars(b, b + 64, std::fabs(x), std::chars_format::scientific).ptr = 0;
    S d;
    char *p = b;
    for (; *p != 'e'; p++)
        if (*p != '.')
            d += *p;
    while (d.size() > 1 && d.back() == '0')
        d.pop_back();
    return layout(x < 0, d, atoi(p + 1) + 1);
}

// the shortest decimal that rounds to steps, and of those the nearest one, by trying every count of
// digits
static S steps_text(int64_t steps, int scale) {
    if (!steps)
        return "0.0";
    mpz_class size = (uint64_t)(steps < 0 ? -steps : steps), over = mpz_class(1) << scale;
    bool even = !(steps & 1);
    for (int places = 0;; places++) {
        mpz_class ten;
        mpz_ui_pow_ui(ten.get_mpz_t(), 10, places);
        mpz_class x = size * ten, q = x / over, r = 2 * (x % over);
        if (r > over || (r == over && mpz_odd_p(q.get_mpz_t())))
            q++;
        mpz_class away = 2 * abs(q * over - x);
        if (q == 0 || !(away < ten || (away == ten && even)))
            continue;
        S d = q.get_str();
        int point = (int)d.size() - places;
        while (d.size() > 1 && d.back() == '0')
            d.pop_back();
        return layout(steps < 0, d, point);
    }
}

static S written(int kind, uint64_t v, int least) {
    char b[80];
    auto based = [&](int base) {
        S s(b, std::to_chars(b, b + 80, v, base).ptr);
        for (char &c : s)
            c = (char)toupper(c);
        size_t w = std::min(least, base == 16 ? 16 : 64);
        return s.size() < w ? S(w - s.size(), '0') + s : s;
    };
    switch (kind) {
    case 11:
        return std::to_string(v);
    case 12:
        return std::to_string((int64_t)v);
    case 13:
        return based(16);
    case 14:
        return based(2);
    case 15: {
        float f;
        uint32_t u = (uint32_t)v;
        memcpy(&f, &u, 4);
        return floating(f);
    }
    case 16: {
        double f;
        memcpy(&f, &v, 8);
        return floating(f);
    }
    case 17:
        return steps_text((int32_t)v, 16);
    case 18:
        return steps_text((int16_t)v, 15);
    default:
        return steps_text((int32_t)v, 31);
    }
}

static S digits(int k, int base) {
    S s;
    for (int i = 0; i < k; i++)
        s += (next() & 1 ? "0123456789abcdef" : "0123456789ABCDEF")[next() % base];
    return s;
}

static S made(int kind, size_t room) {
    static const char odd[] = "0123456789.eE+- _xXgG/:@`\0a,";
    S s;
    if (kind <= 4) {
        int base = kind == 3 ? 16 : kind == 4 ? 2 : 10, full = kind == 3 ? 16 : kind == 4 ? 64 : 20;
        switch (next() % 5) {
        case 0:
            s = digits(1 + next() % (full + 2), base);
            break;
        case 1:
            s = S(next() % (room - 70), '0') + digits(next() % (full + 1), base);
            break;
        case 2: {
            mpz_class x = (mpz_class(1) << (kind == 2 ? 63 : 64)) + (long)(next() % 40) - 20;
            if (!(next() & 3))
                x *= (long)(1 + next() % base);
            s = x.get_str(base);
            break;
        }
        case 3:
            s = mpz_class((unsigned long)(next() >> next() % 64)).get_str(base);
            break;
        default:
            s = digits(next() % (full + 1), base);
            for (int i = 0, k = 1 + next() % 2; i < k; i++)
                s.insert(next() % (s.size() + 1), 1, odd[next() % 28]);
            break;
        }
        if (kind == 2 ? next() % 3 != 0 : next() % 40 == 0)
            s = (next() % 4 ? "-" : "+") + s;
        return s;
    }
    int scale = kind == 5 ? 16 : kind == 6 ? 15 : 31, bits = kind == 6 ? 16 : 32;
    int64_t steps = (int64_t)(next() >> (64 - bits + 1 + next() % bits));
    if (!(next() & 7))
        steps = ((int64_t)1 << (bits - 1)) - (int64_t)(next() % 3);
    long power = 0;
    S d;
    int way = (int)(next() % 6);
    if (way == 0)
        return S(next() & 1 ? "-" : "") + steps_text(steps, scale);
    if (way == 1) {
        d = digits(1 + next() % 25, 10);
        for (char &c : d)
            if (c > '9')
                c = '5';
        power = (long)(next() % 34) - 26 - (long)(next() & 1 ? d.size() : 0);
    } else if (way == 2) {
        s = steps_text(steps, scale);
        for (int i = 0, k = 1 + next() % 2; i < k; i++) {
            size_t at = next() % (s.size() + 1);
            if (next() & 1)
                s.insert(at, 1, odd[next() % 28]);
            else if (at < s.size())
                s[at] = odd[next() % 28];
        }
        return s;
    } else {
        mpz_class x = 2 * steps + 1, five;
        mpz_ui_pow_ui(five.get_mpz_t(), 5, scale + 1);
        d = mpz_class(x * five).get_str();
        power = -(scale + 1);
        if (way == 4) {
            S tail(next() % (room - 90), '0');
            d += tail + "1";
            power -= (long)tail.size() + 1;
        }
        if (way == 5) {
            mpz_class less(d);
            size_t k = 1 + next() % (room - 90);
            d = mpz_class(less - 1).get_str() + S(k, '9');
            power -= (long)k;
        }
    }
    S sign = next() % 3 ? "" : next() & 1 ? "-" : "+";
    long n = (long)d.size();
    switch (next() % 3) {
    case 0:
        return sign + d + "e" + std::to_string(power);
    case 1:
        if (power <= 0 && -power < (long)room - 20 - n)
            return sign + (n > -power ? d.substr(0, n + power) + "." + d.substr(n + power)
                                      : "0." + S(-power - n, '0') + d); /* fall through */
    default: {
        size_t at = next() % (n + 1);
        return sign + d.substr(0, at) + "." + d.substr(at) + "E" +
               (power + n - (long)at > 0 && (next() & 1) ? "+" : "") +
               std::to_string(power + n - (long)at);
    }
    }
}

// the upper 128 bits of 10^k, cut, with the highest bit set
static mpz_class power_of_ten(int k) {
    mpz_class five;
    mpz_ui_pow_ui(five.get_mpz_t(), 5, std::abs(k));
    mpz_class x = k >= 0 ? mpz_class(five << 128) : mpz_class((mpz_class(1) << 1200) / five);
    return x >> (mpz_sizeinbase(x.get_mpz_t(), 2) - 128);
}

static int powers(const S &program) {
    const char *tmp = getenv("TMPDIR") ? getenv("TMPDIR") : "/tmp";
    S a = S(tmp) + "/p_" + std::to_string(getpid()), o = a + "o";
    std::vector<uint64_t> in(667 * 8), got(667 * 2 + 1);
    int wrong = 0;
    for (int i = 0; i < 667; i++)
        in[i * 8] = i;
    FILE *f = fopen(a.c_str(), "w");
    fwrite(in.data(), 8, in.size(), f);
    fclose(f);
    if (system((program + " 8 8 < " + a + " > " + o).c_str()))
        printf("the program failed\n");
    f = fopen(o.c_str(), "r");
    size_t back = fread(got.data(), 8, got.size(), f);
    fclose(f);
    unlink(a.c_str());
    unlink(o.c_str());
    if (back != 667 * 2) {
        printf("kind 8: %zu words\n", back);
        return 1;
    }
    for (int i = 0; i < 667; i++) {
        mpz_class w = power_of_ten(i - 342),
                  g = (mpz_class(got[i * 2]) << 64) + mpz_class(got[i * 2 + 1]);
        if (w != g && wrong++ < 5)
            printf("10^%d is wrong\n", i - 342);
    }
    printf("kind 8: 667 powers of ten, %d wrong\n", wrong);
    return wrong != 0;
}

int main(int argc, char **argv) {
    int kind = atoi(argv[1]);
    S program = argv[2];
    uint64_t count = strtoull(argv[3], 0, 10);
    if (argc > 4)
        seed = strtoull(argv[4], 0, 10);
    else if (getentropy(&seed, 8))
        abort();
    if (kind == 8)
        return powers(program);
    uint64_t shown = seed, wrong = 0, total = 0, nothing = 0;
    const char *tmp = getenv("TMPDIR") ? getenv("TMPDIR") : "/tmp";
    bool writes = kind > 10;
    for (int large = 0; large < (writes ? 1 : 2); large++) {
        size_t words = writes  ? 16
                       : large ? 128
                               : 16,
               room = words * 8 - 8, block = 65536 / words,
               n = (large ? count / 10 : count) / block * block + block, per = writes ? 10 : 2;
        std::vector<uint64_t> in(n * words), got(n * per + 1);
        std::vector<S> texts;
        for (size_t i = 0; i < n; i++) {
            if (writes) {
                uint64_t v = next();
                switch (next() & 3) {
                case 0:
                    v >>= next() % 64;
                    break;
                case 1: {
                    uint64_t t = 1;
                    for (int k = (int)(next() % 20); k; k--)
                        t *= 10;
                    v = t * (1 + next() % 9) + next() % 3 - 1;
                    break;
                }
                case 2:
                    v = 0 - (v >> next() % 64);
                    break;
                }
                if (kind == 18 && i < 65536)
                    v = i;
                if (i < 4)
                    v = (uint64_t[]){0, ~0ull, 1ull << 63, 1ull << 31}[i];
                if (kind == 15 && (v & 0x7F800000) == 0x7F800000)
                    v ^= 0x40000000;
                if (kind == 16 && (v >> 52 & 0x7FF) == 0x7FF)
                    v ^= 1ull << 62;
                in[i * words] = v;
                in[i * words + 1] = 1 + next() % (kind == 13 ? 16 : 64);
                continue;
            }
            S s;
            do
                s = made(kind, room);
            while (s.size() > room);
            texts.push_back(s);
            in[i * words] = s.size();
            memcpy(&in[i * words + 1], s.data(), s.size());
        }
        S a = S(tmp) + "/n_" + std::to_string(getpid()), o = a + "o";
        FILE *f = fopen(a.c_str(), "w");
        fwrite(in.data(), 8, in.size(), f);
        fclose(f);
        if (system((program + " " + std::to_string(kind) + " " + std::to_string(words) + " < " + a +
                    " > " + o)
                       .c_str()))
            printf("the program failed\n");
        f = fopen(o.c_str(), "r");
        size_t back = fread(got.data(), 8, got.size(), f);
        fclose(f);
        unlink(a.c_str());
        unlink(o.c_str());
        if (back != n * per) {
            printf("kind %d: %zu words for %zu\n", kind, back, n * per);
            return 1;
        }
        for (size_t i = 0; i < n; i++) {
            if (writes) {
                uint64_t v = in[i * words];
                S w = written(kind, v, (int)in[i * words + 1]);
                S g((char *)&got[i * per + 1], std::min<uint64_t>(got[i * per], 72));
                if (w != g && wrong++ < 5)
                    printf("kind %d: %016lx gives %s and should give %s\n", kind, v, g.c_str(),
                           w.c_str());
                continue;
            }
            const S &s = texts[i];
            Answer w = kind == 1   ? whole(s, 10, false)
                       : kind == 2 ? whole(s, 10, true)
                       : kind == 3 ? whole(s, 16, false)
                       : kind == 4 ? whole(s, 2, false)
                       : kind == 5 ? fixed(s, 16, 32)
                       : kind == 6 ? fixed(s, 15, 16)
                                   : fixed(s, 31, 32);
            nothing += !w.found;
            if ((w.found != got[i * 2] || w.value != got[i * 2 + 1]) && wrong++ < 5)
                printf("kind %d: %.100s gives %lu %016lx and should give %lu %016lx\n", kind,
                       s.c_str(), got[i * 2], got[i * 2 + 1], w.found, w.value);
        }
        total += n;
    }
    printf("kind %d: %lu numbers, %lu of them no number, %lu wrong, seed %lu\n", kind, total,
           nothing, wrong, shown);
    return wrong != 0;
}
