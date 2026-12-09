#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <string>
#include <unordered_map>
#include <utility>
#include <vector>

struct Doc {
    int id = 0;
    std::string text;
};

static bool is_cont(unsigned char c) { return (c & 0xC0) == 0x80; }

static int char_len(const std::string& s) {
    int n = 0;
    for (unsigned char c : s)
        if (!is_cont(c)) ++n;
    return n;
}

static char32_t decode(const std::string& s, size_t& i) {
    unsigned char c = s[i];
    if (c < 0x80) {
        ++i;
        return c;
    }
    if ((c & 0xE0) == 0xC0 && i + 1 < s.size()) {
        char32_t cp = ((c & 31) << 6) | (s[i + 1] & 63);
        i += 2;
        return cp;
    }
    if ((c & 0xF0) == 0xE0 && i + 2 < s.size()) {
        char32_t cp = ((c & 15) << 12) | ((s[i + 1] & 63) << 6) | (s[i + 2] & 63);
        i += 3;
        return cp;
    }
    ++i;
    return c;
}

static void encode(std::string& o, char32_t cp) {
    if (cp < 0x80) o.push_back(char(cp));
    else if (cp < 0x800) {
        o.push_back(char(0xC0 | (cp >> 6)));
        o.push_back(char(0x80 | (cp & 63)));
    } else {
        o.push_back(char(0xE0 | (cp >> 12)));
        o.push_back(char(0x80 | ((cp >> 6) & 63)));
        o.push_back(char(0x80 | (cp & 63)));
    }
}

static bool is_letter(char32_t c) {
    return (c >= U'A' && c <= U'Z') || (c >= U'a' && c <= U'z') ||
           (c >= U'А' && c <= U'я') || c == U'Ё' || c == U'ё';
}
static bool is_digit(char32_t c) { return c >= U'0' && c <= U'9'; }
static bool is_vowel(char32_t c) {
    return c == U'а' || c == U'е' || c == U'и' || c == U'о' || c == U'у' ||
           c == U'ы' || c == U'э' || c == U'ю' || c == U'я';
}
static char32_t lower_cp(char32_t c) {
    if (c >= U'A' && c <= U'Z') return c - U'A' + U'a';
    if (c >= U'А' && c <= U'Я') return c - U'А' + U'а';
    if (c == U'Ё' || c == U'ё') return U'е';
    return c;
}

static const char* ENDINGS[] = {
    "иями", "ями", "ами", "ого", "его", "ому", "ему", "ыми", "ими",
    "ала", "яла", "ила", "ыла", "али", "яли", "или", "ели",
    "ать", "ять", "ить", "еть", "оть", "уть", "ыть",
    "ость", "иях", "ах", "ях", "ов", "ев", "ам", "ям", "ом", "ем",
    "ой", "ый", "ий", "ая", "яя", "ою", "ею", "ую", "юю",
    "ее", "ие", "ые", "ое", "ей", "ла", "ли", "ло", "на", "но", "ны",
    "ет", "ют", "ут", "а", "я", "ы", "и", "у", "ю", "е", "о", "ь",
};

static bool ends_with(const std::string& s, const char* end) {
    size_t n = std::char_traits<char>::length(end);
    return s.size() >= n && s.compare(s.size() - n, n, end) == 0;
}

static bool stem_has_vowel(const std::string& s) {
    for (size_t i = 0; i < s.size();) {
        char32_t c = decode(s, i);
        if (is_vowel(c)) return true;
    }
    return false;
}

static std::string stem_token(std::string w) {
    if (char_len(w) < 4) return w;
    bool word = true;
    for (size_t i = 0; i < w.size();) {
        char32_t c = decode(w, i);
        if (!is_letter(c)) {
            word = false;
            break;
        }
    }
    if (!word) return w;
    if (ends_with(w, "ся") || ends_with(w, "сь")) {
        std::string cut = w.substr(0, w.size() - std::char_traits<char>::length(ends_with(w, "ся") ? "ся" : "сь"));
        if (char_len(cut) >= 3 && stem_has_vowel(cut)) w.swap(cut);
    }
    for (const char* end : ENDINGS) {
        if (!ends_with(w, end)) continue;
        std::string cut = w.substr(0, w.size() - std::char_traits<char>::length(end));
        if (char_len(cut) >= 3 && stem_has_vowel(cut)) return cut;
    }
    return w;
}

static std::vector<std::string> tokenize(const std::string& text, bool do_stem) {
    std::vector<std::string> out;
    std::string cur;
    auto flush = [&]() {
        if (cur.empty()) return;
        int n = char_len(cur);
        bool digit = true;
        for (size_t i = 0; i < cur.size();) {
            char32_t c = decode(cur, i);
            if (!is_digit(c) && c != U':' && c != U'/' && c != U'.' && c != U'-') digit = false;
        }
        if (n >= 2 || (n == 1 && digit)) {
            if (do_stem) cur = stem_token(cur);
            out.push_back(cur);
        }
        cur.clear();
    };
    for (size_t i = 0; i < text.size();) {
        char32_t c = decode(text, i);
        c = lower_cp(c);
        if (is_letter(c) || is_digit(c)) {
            encode(cur, c);
            continue;
        }
        bool glue = false;
        if (!cur.empty() && i < text.size()) {
            size_t j = i;
            char32_t n = decode(text, j);
            n = lower_cp(n);
            size_t b = 0;
            char32_t prev = decode(cur, b);
            while (b < cur.size()) prev = decode(cur, b);
            glue = (is_letter(prev) && is_letter(n) && c == U'-') ||
                   (is_digit(prev) && is_digit(n) && (c == U':' || c == U'/' || c == U'.' || c == U'-'));
        }
        if (glue) encode(cur, c);
        else flush();
    }
    flush();
    return out;
}

static std::string json_unescape(const std::string& line, size_t pos, size_t& end) {
    std::string o;
    for (size_t i = pos; i < line.size(); ++i) {
        if (line[i] == '\\' && i + 1 < line.size()) {
            char n = line[++i];
            if (n == 'n') o.push_back('\n');
            else if (n == 't') o.push_back('\t');
            else if (n == 'u' && i + 4 < line.size()) {
                int cp = 0;
                for (int k = 0; k < 4; ++k) {
                    char h = line[++i];
                    cp <<= 4;
                    if (h >= '0' && h <= '9') cp += h - '0';
                    else if (h >= 'a' && h <= 'f') cp += h - 'a' + 10;
                    else if (h >= 'A' && h <= 'F') cp += h - 'A' + 10;
                }
                encode(o, char32_t(cp));
            } else o.push_back(n);
            continue;
        }
        if (line[i] == '"') {
            end = i;
            return o;
        }
        o.push_back(line[i]);
    }
    end = line.size();
    return o;
}

static std::string json_field(const std::string& line, const char* key) {
    auto pos = line.find(std::string("\"") + key + "\"");
    if (pos == std::string::npos) return "";
    pos = line.find(':', pos);
    if (pos == std::string::npos) return "";
    pos = line.find('"', pos);
    if (pos == std::string::npos) return "";
    size_t end = pos;
    return json_unescape(line, pos + 1, end);
}

static std::vector<Doc> load_docs(const std::string& path, uint64_t& bytes) {
    std::ifstream in(path);
    if (!in) {
        std::cerr << "не открыть " << path << "\n";
        std::exit(1);
    }
    std::vector<Doc> docs;
    std::string line;
    bytes = 0;
    while (std::getline(in, line)) {
        std::string text = json_field(line, "text");
        if (text.empty()) continue;
        bytes += text.size();
        docs.push_back(Doc{int(docs.size()) + 1, text});
    }
    return docs;
}

struct Count {
    std::unordered_map<std::string, uint64_t> freq;
    uint64_t tokens = 0;
    uint64_t chars = 0;
};

static Count count_tokens(const std::vector<Doc>& docs, size_t limit, bool do_stem) {
    Count c;
    if (limit > docs.size()) limit = docs.size();
    for (size_t i = 0; i < limit; ++i) {
        auto toks = tokenize(docs[i].text, do_stem);
        c.tokens += toks.size();
        for (auto& t : toks) {
            c.chars += char_len(t);
            c.freq[t] += 1;
        }
    }
    return c;
}

static bool contains_term(const std::vector<std::string>& toks, const std::string& term) {
    for (auto& t : toks)
        if (t == term) return true;
    return false;
}

static void write_svg(const std::vector<std::pair<std::string, uint64_t>>& ranked, double C, double a, double b) {
    const int W = 960, H = 560, L = 70, R = 20, T = 30, B = 50;
    auto log10p = [](double x) { return std::log10(x < 1 ? 1 : x); };
    double max_r = double(ranked.size());
    double max_f = double(ranked[0].second);
    std::ofstream out("zipf.svg");
    out << "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<svg xmlns=\"http://www.w3.org/2000/svg\" width=\""
        << W << "\" height=\"" << H << "\" font-family=\"sans-serif\">\n";
    out << "<rect width=\"100%\" height=\"100%\" fill=\"#f7f4ea\"/>\n";
    out << "<text x=\"" << L << "\" y=\"22\" font-size=\"16\">Закон Ципфа, логарифмическая шкала</text>\n";
    auto X = [&](double r) { return L + (log10p(r) / log10p(max_r)) * (W - L - R); };
    auto Y = [&](double f) { return T + (1.0 - log10p(f) / log10p(max_f)) * (H - T - B); };
    out << "<line x1=\"" << L << "\" y1=\"" << T << "\" x2=\"" << L << "\" y2=\"" << H - B
        << "\" stroke=\"#222\"/>\n";
    out << "<line x1=\"" << L << "\" y1=\"" << H - B << "\" x2=\"" << W - R << "\" y2=\"" << H - B
        << "\" stroke=\"#222\"/>\n";
    out << "<text x=\"" << W / 2 << "\" y=\"" << H - 12 << "\" font-size=\"13\" text-anchor=\"middle\">log ранг</text>\n";
    out << "<text x=\"18\" y=\"" << H / 2 << "\" font-size=\"13\" transform=\"rotate(-90 18 " << H / 2
        << ")\">log частота</text>\n";
    out << "<polyline fill=\"none\" stroke=\"#1d4e89\" stroke-width=\"1.4\" points=\"";
    for (size_t i = 0; i < ranked.size(); ++i) {
        if (i % (ranked.size() > 4000 ? 8 : 1)) continue;
        out << X(i + 1) << "," << Y(double(ranked[i].second)) << " ";
    }
    out << "\"/>\n";
    out << "<polyline fill=\"none\" stroke=\"#c4492c\" stroke-width=\"1.6\" points=\"";
    for (size_t i = 0; i < ranked.size(); i += std::max<size_t>(1, ranked.size() / 200)) {
        double f = C / double(i + 1);
        if (f < 1) f = 1;
        out << X(i + 1) << "," << Y(f) << " ";
    }
    out << "\"/>\n";
    out << "<polyline fill=\"none\" stroke=\"#2f7d4a\" stroke-width=\"1.4\" stroke-dasharray=\"5 4\" points=\"";
    for (size_t i = 0; i < ranked.size(); i += std::max<size_t>(1, ranked.size() / 200)) {
        double f = C / std::pow(double(i + 1) + b, a);
        if (f < 1) f = 1;
        out << X(i + 1) << "," << Y(f) << " ";
    }
    out << "\"/>\n";
    out << "<text x=\"" << L + 12 << "\" y=\"48\" font-size=\"13\" fill=\"#1d4e89\">корпус</text>\n";
    out << "<text x=\"" << L + 12 << "\" y=\"66\" font-size=\"13\" fill=\"#c4492c\">Ципф: C/r, C=" << C << "</text>\n";
    out << "<text x=\"" << L + 12 << "\" y=\"84\" font-size=\"13\" fill=\"#2f7d4a\">Мандельброт: C/(r+b)^a, a="
        << a << " b=" << b << "</text>\n";
    out << "</svg>\n";
}

int main(int argc, char** argv) {
    std::string path = argc > 1 ? argv[1] : "corpus.jsonl";
    uint64_t bytes = 0;
    auto docs = load_docs(path, bytes);
    if (docs.empty()) {
        std::cerr << "в файле нет поля text\n";
        return 1;
    }

    using clock = std::chrono::steady_clock;
    std::vector<size_t> cuts;
    for (size_t n = 5000; n < docs.size(); n += 5000) cuts.push_back(n);
    cuts.push_back(docs.size());
    std::cout << "документов\tсекунд\tКБ/с\n";
    Count full;
    double full_sec = 0;
    for (size_t cut : cuts) {
        auto t0 = clock::now();
        Count part = count_tokens(docs, cut, true);
        double sec = std::chrono::duration<double>(clock::now() - t0).count();
        uint64_t part_bytes = 0;
        for (size_t i = 0; i < cut; ++i) part_bytes += docs[i].text.size();
        std::cout << cut << "\t" << sec << "\t" << (part_bytes / 1024.0) / (sec > 0 ? sec : 1) << "\n";
        if (cut == docs.size()) {
            full = std::move(part);
            full_sec = sec;
        }
    }

    std::vector<std::pair<std::string, uint64_t>> ranked(full.freq.begin(), full.freq.end());
    std::sort(ranked.begin(), ranked.end(), [](auto& x, auto& y) {
        if (x.second != y.second) return x.second > y.second;
        return x.first < y.first;
    });

    double C = ranked.empty() ? 1 : double(ranked[0].second);
    double best_a = 1, best_b = 0, best_err = 1e300;
    size_t fit_n = std::min<size_t>(ranked.size(), 400);
    for (int ia = 8; ia <= 14; ++ia) {
        double a = ia / 10.0;
        for (int ib = 0; ib <= 30; ++ib) {
            double b = ib;
            double err = 0;
            for (size_t i = 0; i < fit_n; ++i) {
                double pred = C / std::pow(double(i + 1) + b, a);
                double d = std::log(double(ranked[i].second)) - std::log(pred > 1 ? pred : 1);
                err += d * d;
            }
            if (err < best_err) {
                best_err = err;
                best_a = a;
                best_b = b;
            }
        }
    }
    if (!ranked.empty()) write_svg(ranked, C, best_a, best_b);

    std::ofstream freq("freq.tsv");
    freq << "rank\tterm\tfreq\n";
    for (size_t i = 0; i < ranked.size(); ++i)
        freq << (i + 1) << "\t" << ranked[i].first << "\t" << ranked[i].second << "\n";

    const char* examples[] = {"футболисты", "футболиста", "матча", "командами", "играли", "игра", "победу", "шайбу", "Спартака"};
    std::cout << "\nпримеры стемминга\n";
    for (const char* w : examples) {
        auto raw = tokenize(w, false);
        auto st = tokenize(w, true);
        std::cout << w << " -> " << (raw.empty() ? "-" : raw[0]) << " -> " << (st.empty() ? "-" : st[0]) << "\n";
    }

    const char* queries[] = {"футболисты", "матча", "победу", "команды"};
    std::cout << "\nсовпало документов, сырой токен / стем\n";
    for (const char* q : queries) {
        std::string raw = tokenize(q, false)[0];
        std::string st = tokenize(q, true)[0];
        int hit_raw = 0, hit_stem = 0;
        for (auto& d : docs) {
            auto a = tokenize(d.text, false);
            auto b = tokenize(d.text, true);
            hit_raw += contains_term(a, raw);
            hit_stem += contains_term(b, st);
        }
        std::cout << q << "\t" << hit_raw << "\t" << hit_stem << "\tстем=" << st << "\n";
    }

    std::ofstream stats("stats.txt");
    auto line = [&](const std::string& s) {
        std::cout << s << "\n";
        stats << s << "\n";
    };
    line("файл: " + path);
    line("документов: " + std::to_string(docs.size()));
    line("байт текста: " + std::to_string(bytes));
    line("токенов: " + std::to_string(full.tokens));
    line("уникальных стемов: " + std::to_string(ranked.size()));
    line("средняя длина токена, символы: " + std::to_string(full.tokens ? double(full.chars) / full.tokens : 0));
    line("время полного прохода, с: " + std::to_string(full_sec));
    line("скорость, КБ/с: " + std::to_string((bytes / 1024.0) / (full_sec > 0 ? full_sec : 1)));
    line("Ципф C: " + std::to_string(C));
    line("Мандельброт a: " + std::to_string(best_a));
    line("Мандельброт b: " + std::to_string(best_b));
    line("график: zipf.svg");
    return 0;
}
