// read.cpp: judges reading. read 32|64 PROGRAM count [seed]: texts of many kinds, judged by strtof
// and strtod, and by MPFR for the long ones
#include <charconv>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <gmpxx.h>
#include <mpfr.h>
#include <string>
#include <sys/random.h>
#include <unistd.h>
#include <vector>
static uint64_t seed;

static uint64_t next() {
    uint64_t z = seed += 0x9E3779B97F4A7C15u;
    z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9u;
    z = (z ^ (z >> 27)) * 0x94D049BB133111EBu;
    return z ^ (z >> 31);
}

static bool valid(const std::string &s) {
    size_t i = 0, n = s.size();
    int digits = 0;
    if (i < n && (s[i] == '+' || s[i] == '-'))
        i++;
    while (i < n && isdigit(s[i]))
        i++, digits++;
    if (i < n && s[i] == '.') {
        i++;
        while (i < n && isdigit(s[i]))
            i++, digits++;
    }
    if (!digits)
        return false;
    if (i < n && (s[i] == 'e' || s[i] == 'E')) {
        i++;
        if (i < n && (s[i] == '+' || s[i] == '-'))
            i++;
        size_t b = i;
        while (i < n && isdigit(s[i]))
            i++;
        if (i == b)
            return false;
    }
    return i == n;
}

static uint64_t right(int kind, const std::string &s, bool check) {
    if (!valid(s))
        return ~0ull;
    uint64_t u = 0;
    bool big;
    if (kind == 32) {
        float x = strtof(s.c_str(), 0);
        uint32_t r;
        memcpy(&r, &x, 4);
        u = r;
        big = std::isinf(x);
    } else {
        double x = strtod(s.c_str(), 0);
        memcpy(&u, &x, 8);
        big = std::isinf(x);
    }
    if (check) {
        mpfr_set_emin(kind == 32 ? -148 : -1073);
        mpfr_set_emax(kind == 32 ? 128 : 1024);
        mpfr_t y;
        mpfr_init2(y, kind == 32 ? 24 : 53);
        int t = mpfr_strtofr(y, s.c_str(), 0, 10, MPFR_RNDN);
        t = mpfr_check_range(y, t, MPFR_RNDN);
        mpfr_subnormalize(y, t, MPFR_RNDN);
        uint64_t v = 0;
        if (kind == 32) {
            float x = mpfr_get_flt(y, MPFR_RNDN);
            uint32_t r;
            memcpy(&r, &x, 4);
            v = r;
        } else {
            double x = mpfr_get_d(y, MPFR_RNDN);
            memcpy(&v, &x, 8);
        }
        mpfr_clear(y);
        if (v != u)
            printf("the two judges differ on %s\n", s.c_str());
    }
    return big ? ~0ull : u;
}

// the exact digits of m * 2^e, as whole digits and a power of ten
static std::string exact(const mpz_class &m, int e, long &power) {
    mpz_class x = m;
    power = 0;
    if (e >= 0)
        x <<= e;
    else {
        mpz_class f;
        mpz_ui_pow_ui(f.get_mpz_t(), 5, -e);
        x *= f;
        power = e;
    }
    return x.get_str();
}

static std::string shaped(std::string d, long power) {
    switch (next() % 4) {
    case 0:
        return d + "e" + std::to_string(power);
    case 1: {
        size_t at = 1 + next() % d.size();
        return d.substr(0, at) + "." + d.substr(at) + (next() & 1 ? "e" : "E") +
               std::to_string(power + (long)(d.size() - at));
    }
    case 2:
        if (power < 0 && (size_t)-power < 900 && d.size() < 900) {
            if ((long)d.size() > -power)
                return d.substr(0, d.size() + power) + "." + d.substr(d.size() + power);
            if (-power < 960)
                return "0." + std::string(-power - d.size(), '0') + d;
        }
        if (power >= 0 && power < 400 && d.size() < 400)
            return d + std::string(power, '0'); /* fall through */
    default:
        return "." + d + "e+" + std::to_string(power + (long)d.size());
    }
}

int main(int argc, char **argv) {
    int kind = atoi(argv[1]);
    std::string program = argv[2];
    uint64_t count = strtoull(argv[3], 0, 10);
    if (argc > 4)
        seed = strtoull(argv[4], 0, 10);
    else if (getentropy(&seed, 8))
        abort();
    uint64_t shown = seed, wrong = 0, kinds[8] = {0};
    const char *tmp = getenv("TMPDIR") ? getenv("TMPDIR") : "/tmp";
    mpfr_t unused;
    mpfr_init2(unused, 53);
    for (int large = 0; large < 2; large++) {
        size_t words = large ? 128 : 8, room = words * 8 - 8, per = 65536 / words,
               n = (large ? count / 20 : count) / per * per + per;
        std::vector<std::string> list;
        while (list.size() < n) {
            std::string s;
            int way = (int)(next() % 8);
            double x;
            uint64_t r = next();
            if (kind == 32) {
                float f;
                uint32_t q = (uint32_t)r;
                if (next() & 1)
                    q = (q & 0x807FFFFF) | (uint32_t)(next() % 3) << 23;
                memcpy(&f, &q, 4);
                x = f;
            } else {
                if (!(next() & 7))
                    r &= 0x801FFFFFFFFFFFFFu;
                memcpy(&x, &r, 8);
            }
            if (!std::isfinite(x))
                continue;
            if (!(next() & 63))
                x = (kind == 32 ? 0x1p-149 : 0x1p-1074) * (double)(next() % 4);
            int e;
            double m = std::frexp(std::fabs(x), &e);
            int p = kind == 32 ? 24 : 53, least = kind == 32 ? -149 : -1074;
            int unit = x == 0 ? least : std::max(e - p, least);
            mpz_class whole = (uint64_t)std::ldexp(m, e - unit);
            char b[64];
            auto t = [&](int digits) {
                int k = kind == 32 && digits == 0
                            ? (int)(std::to_chars(b, b + 64, (float)x).ptr - b)
                        : digits == 0 ? (int)(std::to_chars(b, b + 64, x).ptr - b)
                                      : snprintf(b, 64, "%.*e", digits - 1, x);
                return std::string(b, k);
            };
            if (large && way < 5)
                way = 5;
            switch (way) {
            case 0:
                s = t(0);
                break;
            case 1:
                s = t(1 + next() % 20);
                break;
            case 2: {
                std::string d;
                int k = 1 + next() % 19;
                for (int i = 0; i < k; i++)
                    d += (char)('0' + next() % 10);
                s = shaped(d, (long)(next() % (kind == 32 ? 90 : 660)) - (kind == 32 ? 55 : 345));
                break;
            }
            case 3: {
                std::string d;
                int k = 20 + next() % 18;
                for (int i = 0; i < k; i++)
                    d += (char)('0' + next() % 10);
                s = shaped(d, (long)(next() % (kind == 32 ? 90 : 640)) - (kind == 32 ? 70 : 360));
                break;
            }
            case 4: {
                s = t(next() % 20);
                int k = 1 + next() % 2;
                static const char odd[] = "0123456789.eE+- _x\0a,";
                for (int i = 0; i < k; i++) {
                    size_t at = next() % (s.size() + 1);
                    if (next() & 1)
                        s.insert(at, 1, odd[next() % 21]);
                    else if (at < s.size())
                        s[at] = odd[next() % 21];
                }
                break;
            }
            default: {
                long power;
                std::string d = exact(2 * whole + 1, unit - 1, power);
                int change = (int)(next() % 4);
                if (change == 1)
                    d.back()--, d += "99";
                if (change == 2)
                    d += "0001";
                if (change == 1 || change == 2)
                    power -= change == 1 ? 2 : 4;
                if (change == 3) {
                    size_t k = 17 + next() % 12;
                    if (d.size() > k) {
                        power += (long)(d.size() - k);
                        d.resize(k);
                        if (next() & 1)
                            d.back() = (char)(d.back() < '9' ? d.back() + 1 : d.back());
                    }
                }
                s = shaped(d, power);
            }
            }
            if (!(next() & 7) && way != 4)
                s = "-" + s;
            if (s.size() > room || s.find('\0') != std::string::npos)
                continue;
            list.push_back(s);
            kinds[way]++;
        }
        std::string a = std::string(tmp) + "/r_" + std::to_string(getpid()), o = a + "o";
        FILE *f = fopen(a.c_str(), "w");
        for (auto &s : list) {
            std::vector<char> line(words * 8);
            uint64_t k = s.size();
            memcpy(line.data(), &k, 8);
            memcpy(line.data() + 8, s.data(), k);
            fwrite(line.data(), 1, line.size(), f);
        }
        fclose(f);
        if (system((program + " " + std::to_string(kind) + " " + std::to_string(words) + " < " + a +
                    " > " + o)
                       .c_str()))
            printf("the program failed\n");
        std::vector<uint64_t> got(n + 1);
        f = fopen(o.c_str(), "r");
        size_t back = fread(got.data(), 8, n + 1, f);
        fclose(f);
        unlink(a.c_str());
        unlink(o.c_str());
        if (back != n) {
            printf("%zu answers for %zu texts\n", back, n);
            return 1;
        }
        for (size_t i = 0; i < n; i++) {
            uint64_t w = right(kind, list[i], large || !(i & 15));
            if (w != got[i] && wrong++ < 8)
                printf("%.90s%s gives %016lx and should give %016lx\n", list[i].c_str(),
                       list[i].size() > 90 ? "..." : "", got[i], w);
        }
    }
    printf("f%d: ", kind);
    for (int i = 0; i < 8; i++)
        printf("%lu ", kinds[i]);
    printf("texts of 8 kinds, %lu wrong, seed %lu\n", wrong, shown);
    return wrong != 0;
}
