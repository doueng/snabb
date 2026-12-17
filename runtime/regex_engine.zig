//! Pure-Zig regular expression engine with java.util.regex / PCRE2 semantics.
//!
//! Supports literals, `.`, anchors (`^`, `$`, `\A`, `\z`, `\Z`, `\G`, `\b`, `\B`),
//! character classes (`[...]`, `[^...]`, ranges, nested unions `[a-c[x-z]]`,
//! Java intersections `[a-z&&[^bc]]`, POSIX `[:alpha:]`, `\d`/`\w`/`\s`/`\h`/`\v`/`\R`,
//! `\p{...}`/`\P{...}` Unicode & Java properties), greedy/lazy/possessive quantifiers
//! (`*`, `+`, `?`, `{n,m}`), alternation `|`, capturing/non-capturing/named/atomic groups,
//! inline flags `(?imsxduU-imsxduU)` and `(?flags:...)`, backreferences (`\1`..`\9`,
//! `\k<name>`, `(?P=name)`), positive & negative lookahead and (fixed or variable length)
//! lookbehind, `\Q...\E` quoting, `\uXXXX`/`\xHH`/`\x{H}`/`\0nnn`/`\o{n}` escapes,
//! invalid UTF-8 byte tolerance, and an explicit step limit against catastrophic
//! backtracking.
const std = @import("std");
const Allocator = std.mem.Allocator;

pub const unset: usize = std.math.maxInt(usize);

pub const CompileOptions = struct {
    case_insensitive: bool = false,
    multiline: bool = false,
    dotall: bool = false,
    comments: bool = false,
    unix_lines: bool = false,
    literal: bool = false,
    unicode_case: bool = false,
    unicode_character_class: bool = false,
};

pub const MatchMode = enum { find, full, prefix };

pub const CompileError = struct {
    message: []const u8,
    offset: usize,
};

pub const MatchError = error{
    MatchLimitExceeded,
    OutOfMemory,
};

pub const Flags = packed struct(u8) {
    case_insensitive: bool = false,
    multiline: bool = false,
    dotall: bool = false,
    comments: bool = false,
    unix_lines: bool = false,
    unicode_case: bool = false,
    unicode_char_class: bool = false,
    _pad: u1 = 0,
};

// ---------------------------------------------------------------- UTF-8 & Unicode

const Decoded = struct {
    cp: u21,
    len: u8,
    invalid: bool,
};

fn decodeUtf8(s: []const u8, pos: usize) Decoded {
    const b0 = s[pos];
    if (b0 < 0x80) return .{ .cp = b0, .len = 1, .invalid = false };
    if (b0 >= 0xC2 and b0 <= 0xDF) {
        if (pos + 1 < s.len) {
            const b1 = s[pos + 1];
            if ((b1 & 0xC0) == 0x80) {
                const cp: u21 = (@as(u21, b0 & 0x1F) << 6) | (b1 & 0x3F);
                return .{ .cp = cp, .len = 2, .invalid = false };
            }
        }
    } else if (b0 >= 0xE0 and b0 <= 0xEF) {
        if (pos + 2 < s.len) {
            const b1 = s[pos + 1];
            const b2 = s[pos + 2];
            if ((b1 & 0xC0) == 0x80 and (b2 & 0xC0) == 0x80) {
                const cp: u21 = (@as(u21, b0 & 0x0F) << 12) | (@as(u21, b1 & 0x3F) << 6) | (b2 & 0x3F);
                if (cp >= 0x800 and (cp < 0xD800 or cp > 0xDFFF)) {
                    return .{ .cp = cp, .len = 3, .invalid = false };
                }
            }
        }
    } else if (b0 >= 0xF0 and b0 <= 0xF4) {
        if (pos + 3 < s.len) {
            const b1 = s[pos + 1];
            const b2 = s[pos + 2];
            const b3 = s[pos + 3];
            if ((b1 & 0xC0) == 0x80 and (b2 & 0xC0) == 0x80 and (b3 & 0xC0) == 0x80) {
                const cp: u21 = (@as(u21, b0 & 0x07) << 18) | (@as(u21, b1 & 0x3F) << 12) | (@as(u21, b2 & 0x3F) << 6) | (b3 & 0x3F);
                if (cp >= 0x10000 and cp <= 0x10FFFF) {
                    return .{ .cp = cp, .len = 4, .invalid = false };
                }
            }
        }
    }
    return .{ .cp = 0xFFFD, .len = 1, .invalid = true };
}

fn prevUtf8Pos(s: []const u8, pos: usize) usize {
    if (pos == 0) return 0;
    const max_back: usize = @min(pos, 4);
    var back: usize = 1;
    while (back <= max_back) : (back += 1) {
        const start = pos - back;
        const d = decodeUtf8(s, start);
        if (!d.invalid and start + d.len == pos) return start;
    }
    return pos - 1;
}

fn foldLower(cp: u21) u21 {
    if (cp >= 'A' and cp <= 'Z') return cp + 32;
    if (cp < 0x80) return cp;
    if (cp >= 0xC0 and cp <= 0xD6) return cp + 32;
    if (cp >= 0xD8 and cp <= 0xDE) return cp + 32;
    if (cp >= 0x100 and cp <= 0x12E and (cp & 1) == 0) return cp + 1;
    if (cp >= 0x132 and cp <= 0x136 and (cp & 1) == 0) return cp + 1;
    if (cp >= 0x139 and cp <= 0x147 and (cp & 1) == 1) return cp + 1;
    if (cp >= 0x14A and cp <= 0x176 and (cp & 1) == 0) return cp + 1;
    if (cp == 0x178) return 0xFF;
    if (cp >= 0x179 and cp <= 0x17D and (cp & 1) == 1) return cp + 1;
    if (cp >= 0x391 and cp <= 0x3A1) return cp + 32;
    if (cp >= 0x3A3 and cp <= 0x3AB) return cp + 32;
    if (cp >= 0x410 and cp <= 0x42F) return cp + 32;
    if (cp >= 0x400 and cp <= 0x40F) return cp + 0x50;
    return cp;
}

fn cpEq(a: u21, b: u21, icase: bool) bool {
    if (a == b) return true;
    if (!icase) return false;
    return foldLower(a) == foldLower(b);
}

fn isLineTerm(cp: u21, unix_lines: bool) bool {
    if (cp == '\n') return true;
    if (unix_lines) return false;
    return cp == '\r' or cp == 0x85 or cp == 0x2028 or cp == 0x2029;
}

fn isAsciiSpace(cp: u21) bool {
    return cp == ' ' or cp == '\t' or cp == '\n' or cp == '\r' or cp == 0x0B or cp == 0x0C;
}

fn isUnicodeSpace(cp: u21) bool {
    if (cp < 0x80) return isAsciiSpace(cp);
    return cp == 0x85 or cp == 0xA0 or cp == 0x1680 or
        (cp >= 0x2000 and cp <= 0x200A) or cp == 0x2028 or cp == 0x2029 or
        cp == 0x202F or cp == 0x205F or cp == 0x3000;
}

fn isJavaWhitespace(cp: u21) bool {
    return isUnicodeSpace(cp) or (cp >= 0x1C and cp <= 0x1F);
}

fn isHorizSpace(cp: u21) bool {
    return cp == ' ' or cp == '\t' or cp == 0xA0 or cp == 0x1680 or
        (cp >= 0x2000 and cp <= 0x200A) or cp == 0x202F or cp == 0x205F or cp == 0x3000;
}

fn isVertSpace(cp: u21) bool {
    return cp == '\n' or cp == 0x0B or cp == 0x0C or cp == '\r' or
        cp == 0x85 or cp == 0x2028 or cp == 0x2029;
}

fn isUnicodeLower(cp: u21) bool {
    if (cp >= 'a' and cp <= 'z') return true;
    if (cp < 0x80) return false;
    if (cp == 0xB5 or (cp >= 0xDF and cp <= 0xF6) or (cp >= 0xF8 and cp <= 0xFF)) return true;
    if (cp >= 0x101 and cp <= 0x12F and (cp & 1) == 1) return true;
    if (cp >= 0x133 and cp <= 0x137 and (cp & 1) == 1) return true;
    if (cp >= 0x13A and cp <= 0x148 and (cp & 1) == 0) return true;
    if (cp >= 0x14B and cp <= 0x177 and (cp & 1) == 1) return true;
    if (cp >= 0x17A and cp <= 0x17E and (cp & 1) == 0) return true;
    if (cp >= 0x3AC and cp <= 0x3CE) return true;
    if (cp >= 0x430 and cp <= 0x45F) return true;
    if (cp >= 0x1E01 and cp <= 0x1EF9 and (cp & 1) == 1) return true;
    return false;
}

fn isUnicodeUpper(cp: u21) bool {
    if (cp >= 'A' and cp <= 'Z') return true;
    if (cp < 0x80) return false;
    if ((cp >= 0xC0 and cp <= 0xD6) or (cp >= 0xD8 and cp <= 0xDE)) return true;
    if (cp >= 0x100 and cp <= 0x12E and (cp & 1) == 0) return true;
    if (cp >= 0x132 and cp <= 0x136 and (cp & 1) == 0) return true;
    if (cp >= 0x139 and cp <= 0x147 and (cp & 1) == 1) return true;
    if (cp >= 0x14A and cp <= 0x176 and (cp & 1) == 0) return true;
    if (cp == 0x178 or (cp >= 0x179 and cp <= 0x17D and (cp & 1) == 1)) return true;
    if ((cp >= 0x391 and cp <= 0x3A1) or (cp >= 0x3A3 and cp <= 0x3AB)) return true;
    if (cp >= 0x400 and cp <= 0x42F) return true;
    if (cp >= 0x1E00 and cp <= 0x1EF8 and (cp & 1) == 0) return true;
    return false;
}

fn isUnicodeLetter(cp: u21) bool {
    if ((cp >= 'A' and cp <= 'Z') or (cp >= 'a' and cp <= 'z')) return true;
    if (cp < 0x80) return false;
    if (isUnicodeLower(cp) or isUnicodeUpper(cp)) return true;
    // Latin Extended, Greek, Cyrillic, Armenian, Hebrew, Arabic, Devanagari, Thai, CJK, Kana, Hangul
    return cp == 0xAA or cp == 0xBA or
        (cp >= 0x100 and cp <= 0x2AF) or
        (cp >= 0x370 and cp <= 0x3FF and cp != 0x37E and cp != 0x387) or
        (cp >= 0x400 and cp <= 0x52F) or
        (cp >= 0x531 and cp <= 0x556) or (cp >= 0x561 and cp <= 0x587) or
        (cp >= 0x5D0 and cp <= 0x5EA) or
        (cp >= 0x620 and cp <= 0x64A) or (cp >= 0x66E and cp <= 0x6D3) or
        (cp >= 0x904 and cp <= 0x939) or (cp >= 0x958 and cp <= 0x961) or
        (cp >= 0xE01 and cp <= 0xE30) or (cp >= 0xE32 and cp <= 0xE33) or (cp >= 0xE40 and cp <= 0xE46) or
        (cp >= 0x1E00 and cp <= 0x1FFF) or
        (cp >= 0x3041 and cp <= 0x3096) or (cp >= 0x30A1 and cp <= 0x30FA) or
        (cp >= 0x3400 and cp <= 0x4DBF) or (cp >= 0x4E00 and cp <= 0x9FFF) or
        (cp >= 0xAC00 and cp <= 0xD7A3) or (cp >= 0xF900 and cp <= 0xFAFF) or
        (cp >= 0x20000 and cp <= 0x2FA1F);
}

fn isUnicodeDecimalDigit(cp: u21) bool {
    if (cp >= '0' and cp <= '9') return true;
    if (cp < 0x80) return false;
    return (cp >= 0x660 and cp <= 0x669) or (cp >= 0x6F0 and cp <= 0x6F9) or
        (cp >= 0x966 and cp <= 0x96F) or (cp >= 0xFF10 and cp <= 0xFF19);
}

fn isUnicodeNumber(cp: u21) bool {
    if (isUnicodeDecimalDigit(cp)) return true;
    return cp == 0xB2 or cp == 0xB3 or cp == 0xB9 or
        (cp >= 0xBC and cp <= 0xBE) or
        (cp >= 0x2150 and cp <= 0x2189);
}

fn isAsciiPunct(cp: u21) bool {
    return (cp >= 0x21 and cp <= 0x2F) or (cp >= 0x3A and cp <= 0x40) or
        (cp >= 0x5B and cp <= 0x60) or (cp >= 0x7B and cp <= 0x7E);
}

fn isUnicodePunct(cp: u21) bool {
    if (cp < 0x80) {
        return cp == '!' or cp == '"' or cp == '#' or cp == '%' or cp == '&' or
            cp == '\'' or cp == '(' or cp == ')' or cp == '*' or cp == ',' or
            cp == '-' or cp == '.' or cp == '/' or cp == ':' or cp == ';' or
            cp == '?' or cp == '@' or cp == '[' or cp == '\\' or cp == ']' or
            cp == '_' or cp == '{' or cp == '}';
    }
    return cp == 0xA1 or cp == 0xA7 or cp == 0xAB or cp == 0xB6 or cp == 0xB7 or
        cp == 0xBB or cp == 0xBF or (cp >= 0x2010 and cp <= 0x2027) or
        (cp >= 0x2030 and cp <= 0x205E) or (cp >= 0x3001 and cp <= 0x3003) or
        (cp >= 0x3008 and cp <= 0x301F) or (cp >= 0xFF01 and cp <= 0xFF0F) or
        (cp >= 0xFF1A and cp <= 0xFF20) or (cp >= 0xFF3B and cp <= 0xFF40) or
        (cp >= 0xFF5B and cp <= 0xFF65);
}

fn isUnicodeSymbol(cp: u21) bool {
    if (cp < 0x80) {
        return cp == '$' or cp == '+' or cp == '<' or cp == '=' or cp == '>' or
            cp == '^' or cp == '`' or cp == '|' or cp == '~';
    }
    return (cp >= 0xA2 and cp <= 0xA6) or cp == 0xA8 or cp == 0xA9 or cp == 0xAC or
        cp == 0xAE or cp == 0xAF or cp == 0xB0 or cp == 0xB1 or cp == 0xB4 or
        cp == 0xB8 or cp == 0xD7 or cp == 0xF7 or
        (cp >= 0x20A0 and cp <= 0x20CF) or (cp >= 0x2190 and cp <= 0x2BFF) or
        (cp >= 0x1F300 and cp <= 0x1FAFF);
}

fn isUnicodeMark(cp: u21) bool {
    return (cp >= 0x300 and cp <= 0x36F) or (cp >= 0x483 and cp <= 0x489) or
        (cp >= 0x591 and cp <= 0x5BD) or (cp >= 0x64B and cp <= 0x65F) or
        (cp >= 0x901 and cp <= 0x903) or (cp >= 0x93C and cp <= 0x94F) or
        (cp >= 0xFE00 and cp <= 0xFE0F) or (cp >= 0xFE20 and cp <= 0xFE2F);
}

fn isUnicodeControl(cp: u21) bool {
    return cp <= 0x1F or (cp >= 0x7F and cp <= 0x9F);
}

fn isWordChar(cp: u21, unicode: bool) bool {
    if (cp < 0x80) {
        return (cp >= '0' and cp <= '9') or (cp >= 'A' and cp <= 'Z') or
            (cp >= 'a' and cp <= 'z') or cp == '_';
    }
    if (!unicode) return false;
    return isUnicodeLetter(cp) or isUnicodeNumber(cp) or isUnicodeMark(cp) or cp == 0x200C or cp == 0x200D;
}

const PropKind = enum(u8) {
    // POSIX ASCII
    posix_lower,
    posix_upper,
    posix_ascii,
    posix_alpha,
    posix_digit,
    posix_alnum,
    posix_punct,
    posix_graph,
    posix_print,
    posix_blank,
    posix_cntrl,
    posix_xdigit,
    posix_space,
    // Unicode / Java
    letter,
    letter_lower,
    letter_upper,
    number,
    digit_nd,
    punct,
    symbol,
    mark,
    separator,
    control,
    whitespace,
    java_whitespace,
    letter_or_digit,
    word_unicode,
    any_cp,
    // Scripts
    script_latin,
    script_greek,
    script_cyrillic,
    script_han,
    script_hiragana,
    script_katakana,
    script_hangul,
    script_arabic,
    script_hebrew,
    script_devanagari,
};

fn lookupProp(raw_name: []const u8) ?PropKind {
    // Strip leading "Is" or "In" prefix for Unicode categories/scripts when present
    if (std.mem.eql(u8, raw_name, "Lower") or std.mem.eql(u8, raw_name, "lower")) return .posix_lower;
    if (std.mem.eql(u8, raw_name, "Upper") or std.mem.eql(u8, raw_name, "upper")) return .posix_upper;
    if (std.mem.eql(u8, raw_name, "ASCII") or std.mem.eql(u8, raw_name, "ascii")) return .posix_ascii;
    if (std.mem.eql(u8, raw_name, "Alpha") or std.mem.eql(u8, raw_name, "alpha")) return .posix_alpha;
    if (std.mem.eql(u8, raw_name, "Digit") or std.mem.eql(u8, raw_name, "digit")) return .posix_digit;
    if (std.mem.eql(u8, raw_name, "Alnum") or std.mem.eql(u8, raw_name, "alnum")) return .posix_alnum;
    if (std.mem.eql(u8, raw_name, "Punct") or std.mem.eql(u8, raw_name, "punct")) return .posix_punct;
    if (std.mem.eql(u8, raw_name, "Graph") or std.mem.eql(u8, raw_name, "graph")) return .posix_graph;
    if (std.mem.eql(u8, raw_name, "Print") or std.mem.eql(u8, raw_name, "print")) return .posix_print;
    if (std.mem.eql(u8, raw_name, "Blank") or std.mem.eql(u8, raw_name, "blank")) return .posix_blank;
    if (std.mem.eql(u8, raw_name, "Cntrl") or std.mem.eql(u8, raw_name, "cntrl")) return .posix_cntrl;
    if (std.mem.eql(u8, raw_name, "XDigit") or std.mem.eql(u8, raw_name, "xdigit") or
        std.mem.eql(u8, raw_name, "Hex_Digit") or std.mem.eql(u8, raw_name, "ASCII_Hex_Digit")) return .posix_xdigit;
    if (std.mem.eql(u8, raw_name, "Space") or std.mem.eql(u8, raw_name, "space")) return .posix_space;
    if (std.mem.eql(u8, raw_name, "word")) return .word_unicode;

    // Java Character properties
    if (std.mem.eql(u8, raw_name, "javaLowerCase")) return .letter_lower;
    if (std.mem.eql(u8, raw_name, "javaUpperCase")) return .letter_upper;
    if (std.mem.eql(u8, raw_name, "javaWhitespace")) return .java_whitespace;
    if (std.mem.eql(u8, raw_name, "javaLetter") or std.mem.eql(u8, raw_name, "javaAlphabetic")) return .letter;
    if (std.mem.eql(u8, raw_name, "javaDigit")) return .digit_nd;
    if (std.mem.eql(u8, raw_name, "javaLetterOrDigit")) return .letter_or_digit;

    const name = if (std.mem.startsWith(u8, raw_name, "Is") and raw_name.len > 2) raw_name[2..] else raw_name;
    if (std.mem.eql(u8, name, "L") or std.mem.eql(u8, name, "Letter") or
        std.mem.eql(u8, name, "Alphabetic") or std.mem.eql(u8, name, "LC") or
        std.mem.eql(u8, name, "Lo") or std.mem.eql(u8, name, "Lm") or std.mem.eql(u8, name, "Lt")) return .letter;
    if (std.mem.eql(u8, name, "Ll") or std.mem.eql(u8, name, "Lowercase_Letter")) return .letter_lower;
    if (std.mem.eql(u8, name, "Lu") or std.mem.eql(u8, name, "Uppercase_Letter")) return .letter_upper;
    if (std.mem.eql(u8, name, "N") or std.mem.eql(u8, name, "Number") or std.mem.eql(u8, name, "Nl") or std.mem.eql(u8, name, "No")) return .number;
    if (std.mem.eql(u8, name, "Nd") or std.mem.eql(u8, name, "Digit") or std.mem.eql(u8, name, "Decimal_Number")) return .digit_nd;
    if (std.mem.eql(u8, name, "P") or std.mem.eql(u8, name, "Punctuation") or
        std.mem.eql(u8, name, "Pc") or std.mem.eql(u8, name, "Pd") or std.mem.eql(u8, name, "Ps") or
        std.mem.eql(u8, name, "Pe") or std.mem.eql(u8, name, "Pi") or std.mem.eql(u8, name, "Pf") or
        std.mem.eql(u8, name, "Po")) return .punct;
    if (std.mem.eql(u8, name, "S") or std.mem.eql(u8, name, "Symbol") or
        std.mem.eql(u8, name, "Sm") or std.mem.eql(u8, name, "Sc") or std.mem.eql(u8, name, "Sk") or
        std.mem.eql(u8, name, "So")) return .symbol;
    if (std.mem.eql(u8, name, "M") or std.mem.eql(u8, name, "Mark") or
        std.mem.eql(u8, name, "Mn") or std.mem.eql(u8, name, "Mc") or std.mem.eql(u8, name, "Me")) return .mark;
    if (std.mem.eql(u8, name, "Z") or std.mem.eql(u8, name, "Separator") or
        std.mem.eql(u8, name, "Zs") or std.mem.eql(u8, name, "Zl") or std.mem.eql(u8, name, "Zp")) return .separator;
    if (std.mem.eql(u8, name, "C") or std.mem.eql(u8, name, "Cc") or std.mem.eql(u8, name, "Cf") or
        std.mem.eql(u8, name, "Control")) return .control;
    if (std.mem.eql(u8, name, "White_Space") or std.mem.eql(u8, name, "WhiteSpace")) return .whitespace;
    if (std.mem.eql(u8, name, "Any") or std.mem.eql(u8, name, "Assigned")) return .any_cp;
    if (std.mem.eql(u8, name, "Latin") or std.mem.eql(u8, name, "BasicLatin")) return .script_latin;
    if (std.mem.eql(u8, name, "Greek")) return .script_greek;
    if (std.mem.eql(u8, name, "Cyrillic")) return .script_cyrillic;
    if (std.mem.eql(u8, name, "Han")) return .script_han;
    if (std.mem.eql(u8, name, "Hiragana")) return .script_hiragana;
    if (std.mem.eql(u8, name, "Katakana")) return .script_katakana;
    if (std.mem.eql(u8, name, "Hangul")) return .script_hangul;
    if (std.mem.eql(u8, name, "Arabic")) return .script_arabic;
    if (std.mem.eql(u8, name, "Hebrew")) return .script_hebrew;
    if (std.mem.eql(u8, name, "Devanagari")) return .script_devanagari;
    return null;
}

fn matchProp(kind: PropKind, cp: u21, icase: bool) bool {
    return switch (kind) {
        .posix_lower => (cp >= 'a' and cp <= 'z') or (icase and cp >= 'A' and cp <= 'Z'),
        .posix_upper => (cp >= 'A' and cp <= 'Z') or (icase and cp >= 'a' and cp <= 'z'),
        .posix_ascii => cp <= 0x7F,
        .posix_alpha => (cp >= 'A' and cp <= 'Z') or (cp >= 'a' and cp <= 'z'),
        .posix_digit => cp >= '0' and cp <= '9',
        .posix_alnum => (cp >= 'A' and cp <= 'Z') or (cp >= 'a' and cp <= 'z') or (cp >= '0' and cp <= '9'),
        .posix_punct => isAsciiPunct(cp),
        .posix_graph => cp >= 0x21 and cp <= 0x7E,
        .posix_print => cp >= 0x20 and cp <= 0x7E,
        .posix_blank => cp == ' ' or cp == '\t',
        .posix_cntrl => cp <= 0x1F or cp == 0x7F,
        .posix_xdigit => (cp >= '0' and cp <= '9') or (cp >= 'a' and cp <= 'f') or (cp >= 'A' and cp <= 'F'),
        .posix_space => isAsciiSpace(cp),
        .letter => isUnicodeLetter(cp),
        .letter_lower => isUnicodeLower(cp) or (icase and isUnicodeUpper(cp)),
        .letter_upper => isUnicodeUpper(cp) or (icase and isUnicodeLower(cp)),
        .number => isUnicodeNumber(cp),
        .digit_nd => isUnicodeDecimalDigit(cp),
        .punct => isUnicodePunct(cp),
        .symbol => isUnicodeSymbol(cp),
        .mark => isUnicodeMark(cp),
        .separator => cp == ' ' or cp == 0xA0 or cp == 0x1680 or (cp >= 0x2000 and cp <= 0x200A) or cp == 0x2028 or cp == 0x2029 or cp == 0x202F or cp == 0x205F or cp == 0x3000,
        .control => isUnicodeControl(cp),
        .whitespace => isUnicodeSpace(cp),
        .java_whitespace => isJavaWhitespace(cp),
        .letter_or_digit => isUnicodeLetter(cp) or isUnicodeDecimalDigit(cp),
        .word_unicode => isWordChar(cp, true),
        .any_cp => true,
        .script_latin => (cp >= 'A' and cp <= 'Z') or (cp >= 'a' and cp <= 'z') or
            (cp >= 0xC0 and cp <= 0x2AF and cp != 0xD7 and cp != 0xF7) or
            (cp >= 0x1E00 and cp <= 0x1EFF),
        .script_greek => (cp >= 0x370 and cp <= 0x3FF) or (cp >= 0x1F00 and cp <= 0x1FFF),
        .script_cyrillic => cp >= 0x400 and cp <= 0x52F,
        .script_han => (cp >= 0x3400 and cp <= 0x4DBF) or (cp >= 0x4E00 and cp <= 0x9FFF) or
            (cp >= 0xF900 and cp <= 0xFAFF) or (cp >= 0x20000 and cp <= 0x2FA1F),
        .script_hiragana => cp >= 0x3040 and cp <= 0x309F,
        .script_katakana => (cp >= 0x30A0 and cp <= 0x30FF) or (cp >= 0x31F0 and cp <= 0x31FF),
        .script_hangul => (cp >= 0x1100 and cp <= 0x11FF) or (cp >= 0x3130 and cp <= 0x318F) or (cp >= 0xAC00 and cp <= 0xD7AF),
        .script_arabic => cp >= 0x600 and cp <= 0x6FF,
        .script_hebrew => cp >= 0x590 and cp <= 0x5FF,
        .script_devanagari => cp >= 0x900 and cp <= 0x97F,
    };
}

// ---------------------------------------------------------------- Bytecode & Classes

const BuiltinClass = enum(u8) {
    digit,
    word,
    space,
    horiz_space,
    vert_space,
};

fn matchBuiltin(kind: BuiltinClass, cp: u21, unicode: bool) bool {
    return switch (kind) {
        .digit => if (unicode) isUnicodeDecimalDigit(cp) else (cp >= '0' and cp <= '9'),
        .word => isWordChar(cp, unicode),
        .space => if (unicode) isUnicodeSpace(cp) else isAsciiSpace(cp),
        .horiz_space => isHorizSpace(cp),
        .vert_space => isVertSpace(cp),
    };
}

const AnchorKind = enum(u8) {
    caret,
    dollar,
    text_start,
    text_end,
    text_end_opt_nl,
    match_start,
    word_boundary,
    non_word_boundary,
};

const CpRange = struct { lo: u21, hi: u21 };
const PropRef = struct { kind: PropKind, negated: bool };

const CharClass = struct {
    ascii: [2]u64 = .{ 0, 0 },
    ranges: []const CpRange = &.{},
    props: []const PropRef = &.{},
    intersections: []const u32 = &.{},
    negated: bool = false,
    has_non_ascii_or_props: bool = false,

    fn matches(self: *const CharClass, all_classes: []const CharClass, cp: u21, invalid_utf8: bool, icase: bool) bool {
        var matched: bool = false;
        if (!invalid_utf8) {
            if (cp < 128) {
                const b: u7 = @intCast(cp);
                matched = ((self.ascii[b >> 6] >> @as(u6, @truncate(b))) & 1) != 0;
            } else if (self.has_non_ascii_or_props) {
                for (self.ranges) |r| {
                    if (cp >= r.lo and cp <= r.hi) {
                        matched = true;
                        break;
                    }
                    if (icase) {
                        const fl = foldLower(cp);
                        if (fl >= foldLower(r.lo) and fl <= foldLower(r.hi)) {
                            matched = true;
                            break;
                        }
                        var c = r.lo;
                        if (r.hi - r.lo <= 64) {
                            while (c <= r.hi) : (c += 1) {
                                if (cpEq(cp, c, true)) {
                                    matched = true;
                                    break;
                                }
                            }
                            if (matched) break;
                        }
                    }
                }
                if (!matched) {
                    for (self.props) |pr| {
                        const hit = matchProp(pr.kind, cp, icase);
                        if (if (pr.negated) !hit else hit) {
                            matched = true;
                            break;
                        }
                    }
                }
            }
        }
        for (self.intersections) |sub_idx| {
            if (!matched) break;
            if (!all_classes[sub_idx].matches(all_classes, cp, invalid_utf8, icase)) {
                matched = false;
                break;
            }
        }
        return if (self.negated) !matched else matched;
    }
};

const NamedGroup = struct {
    name: []const u8,
    index: u32,
};

const SubProg = struct {
    start_pc: u32,
    min_chars: usize,
    max_chars: ?usize,
};

const Inst = union(enum) {
    char: struct { cp: u21, icase: bool },
    ascii_lit: struct { start: u32, len: u16, icase: bool },
    any: struct { dotall: bool, unix_lines: bool },
    class: struct { idx: u32, icase: bool },
    builtin_class: struct { kind: BuiltinClass, negated: bool, unicode: bool },
    linebreak,
    anchor: struct { kind: AnchorKind, multiline: bool, unix_lines: bool, unicode: bool },
    jump: u32,
    split: struct { primary: u32, secondary: u32 },
    save: u16,
    backref: struct { group: u16, icase: bool },
    loop_save: u16,
    loop_check: struct { slot: u16, target: u32 },
    rep_reset: u16,
    rep_inc: u16,
    rep_lt: struct { slot: u16, limit: u32, target: u32 },
    rep_ge: struct { slot: u16, limit: u32, target: u32 },
    mark_push,
    mark_cut,
    lookaround: struct { sub_idx: u32, positive: bool, behind: bool },
    end_at_target,
    match,
};

pub const Compiled = struct {
    insts: []Inst,
    literals: []u8,
    classes: []CharClass,
    subprogs: []SubProg,
    named_groups: []NamedGroup,
    num_groups: u32,
    num_loop_slots: u16,
    num_rep_slots: u16,
    anchored_start: bool,
    literal_prefix_start: u32,
    literal_prefix_len: u16,
    first_byte_mask: ?[4]u64,

    pub fn deinit(self: *Compiled, allocator: Allocator) void {
        allocator.free(self.insts);
        allocator.free(self.literals);
        for (self.classes) |c| {
            if (c.ranges.len > 0) allocator.free(c.ranges);
            if (c.props.len > 0) allocator.free(c.props);
            if (c.intersections.len > 0) allocator.free(c.intersections);
        }
        allocator.free(self.classes);
        allocator.free(self.subprogs);
        for (self.named_groups) |ng| allocator.free(ng.name);
        allocator.free(self.named_groups);
        self.* = undefined;
    }

    pub fn groupCount(self: *const Compiled) u32 {
        return self.num_groups;
    }

    pub fn groupNumber(self: *const Compiled, name: []const u8) ?u32 {
        for (self.named_groups) |ng| {
            if (std.mem.eql(u8, ng.name, name)) return ng.index;
        }
        return null;
    }

    pub fn compile(
        allocator: Allocator,
        pattern: []const u8,
        opts: CompileOptions,
        max_groups: u32,
        err_out: ?*CompileError,
    ) error{ PatternSyntax, OutOfMemory }!Compiled {
        var c = Compiler.init(allocator, pattern, opts, max_groups, err_out);
        defer c.deinitTemp();
        return c.compile();
    }

    pub fn match(
        self: *const Compiled,
        subject: []const u8,
        from: usize,
        mode: MatchMode,
        ovector: []usize,
        step_limit: u32,
    ) MatchError!bool {
        if (from > subject.len) return false;
        const needed = 2 * (@as(usize, self.num_groups) + 1);
        std.debug.assert(ovector.len >= needed);
        var vm = VM.init(self, subject, from, mode, step_limit);
        defer vm.deinit();
        return vm.exec(ovector[0..needed]);
    }
};

// ---------------------------------------------------------------- AST & Parser

const NodeIdx = u32;
const null_node: NodeIdx = std.math.maxInt(NodeIdx);

const RepeatKind = enum { greedy, lazy, possessive };

const Node = union(enum) {
    empty,
    char: struct { cp: u21, icase: bool },
    any: struct { dotall: bool, unix_lines: bool },
    class: struct { idx: u32, icase: bool },
    builtin_class: struct { kind: BuiltinClass, negated: bool, unicode: bool },
    linebreak,
    anchor: struct { kind: AnchorKind, multiline: bool, unix_lines: bool, unicode: bool },
    backref: struct { group: u16, icase: bool },
    named_backref: struct { name_start: u32, name_len: u16, icase: bool },
    concat: struct { start: u32, len: u32 },
    alt: struct { start: u32, len: u32 },
    repeat: struct {
        child: NodeIdx,
        min: u32,
        max: ?u32,
        kind: RepeatKind,
    },
    capture: struct { group: u32, child: NodeIdx },
    atomic: struct { child: NodeIdx },
    lookaround: struct { child: NodeIdx, positive: bool, behind: bool },
};

const Bounds = struct { min: usize, max: ?usize };

const Compiler = struct {
    alloc: Allocator,
    src: []const u8,
    pos: usize,
    flags: Flags,
    max_groups: u32,
    err_out: ?*CompileError,

    // AST arena (freed after compile)
    nodes: std.ArrayList(Node) = .empty,
    children: std.ArrayList(NodeIdx) = .empty,
    depth: u32 = 0,

    // Output pools (transferred to Compiled on success)
    insts: std.ArrayList(Inst) = .empty,
    literals: std.ArrayList(u8) = .empty,
    classes: std.ArrayList(CharClass) = .empty,
    subprogs: std.ArrayList(SubProg) = .empty,
    named_groups: std.ArrayList(NamedGroup) = .empty,
    num_groups: u32 = 0,
    num_loop_slots: u16 = 0,
    num_rep_slots: u16 = 0,
    literal_mode: bool = false,
    pending_subs: std.ArrayList(struct { child: NodeIdx, behind: bool }) = .empty,

    const max_depth: u32 = 128;

    fn init(alloc: Allocator, src: []const u8, opts: CompileOptions, max_groups: u32, err_out: ?*CompileError) Compiler {
        return .{
            .alloc = alloc,
            .src = src,
            .pos = 0,
            .flags = .{
                .case_insensitive = opts.case_insensitive,
                .multiline = opts.multiline,
                .dotall = opts.dotall,
                .comments = opts.comments,
                .unix_lines = opts.unix_lines,
                .unicode_case = opts.unicode_case,
                .unicode_char_class = opts.unicode_character_class,
            },
            .max_groups = max_groups,
            .err_out = err_out,
            .literal_mode = opts.literal,
        };
    }

    fn deinitTemp(self: *Compiler) void {
        self.nodes.deinit(self.alloc);
        self.children.deinit(self.alloc);
        self.pending_subs.deinit(self.alloc);
    }

    fn cleanupOwned(self: *Compiler) void {
        self.insts.deinit(self.alloc);
        self.literals.deinit(self.alloc);
        for (self.classes.items) |c| {
            if (c.ranges.len > 0) self.alloc.free(c.ranges);
            if (c.props.len > 0) self.alloc.free(c.props);
            if (c.intersections.len > 0) self.alloc.free(c.intersections);
        }
        self.classes.deinit(self.alloc);
        self.subprogs.deinit(self.alloc);
        for (self.named_groups.items) |ng| self.alloc.free(ng.name);
        self.named_groups.deinit(self.alloc);
    }

    fn fail(self: *Compiler, msg: []const u8) error{PatternSyntax} {
        if (self.err_out) |e| {
            e.* = .{ .message = msg, .offset = self.pos };
        }
        return error.PatternSyntax;
    }

    fn addNode(self: *Compiler, n: Node) error{OutOfMemory}!NodeIdx {
        const idx: NodeIdx = @intCast(self.nodes.items.len);
        try self.nodes.append(self.alloc, n);
        return idx;
    }

    fn compile(self: *Compiler) error{ PatternSyntax, OutOfMemory }!Compiled {
        errdefer self.cleanupOwned();

        const root = if (self.literal_mode) try self.parseLiteralPattern() else blk: {
            // Parse optional leading PCRE2 verbs (*LF), (*ANY), (*CRLF), (*CR), (*ANYCRLF), (*UTF), (*UCP)
            while (self.pos + 2 < self.src.len and self.src[self.pos] == '(' and self.src[self.pos + 1] == '*') {
                if (std.mem.indexOfScalarPos(u8, self.src, self.pos + 2, ')')) |close| {
                    const verb = self.src[self.pos + 2 .. close];
                    if (std.mem.eql(u8, verb, "LF")) {
                        self.flags.unix_lines = true;
                        self.pos = close + 1;
                        continue;
                    } else if (std.mem.eql(u8, verb, "ANY") or std.mem.eql(u8, verb, "CRLF") or std.mem.eql(u8, verb, "ANYCRLF") or std.mem.eql(u8, verb, "CR")) {
                        self.flags.unix_lines = false;
                        self.pos = close + 1;
                        continue;
                    } else if (std.mem.eql(u8, verb, "UTF")) {
                        self.pos = close + 1;
                        continue;
                    } else if (std.mem.eql(u8, verb, "UCP")) {
                        self.flags.unicode_char_class = true;
                        self.pos = close + 1;
                        continue;
                    }
                }
                break;
            }

            const r = try self.parseAlt(false);
            if (self.pos != self.src.len) {
                return self.fail("unmatched closing parenthesis");
            }
            break :blk r;
        };

        // Emit main program: save(0), body, save(1), match
        try self.insts.append(self.alloc, .{ .save = 0 });
        try self.emitNode(root);
        try self.insts.append(self.alloc, .{ .save = 1 });
        try self.insts.append(self.alloc, .match);

        var sub_i: usize = 0;
        while (sub_i < self.pending_subs.items.len) : (sub_i += 1) {
            const p = self.pending_subs.items[sub_i];
            const start_pc: u32 = @intCast(self.insts.items.len);
            try self.emitNode(p.child);
            if (p.behind) {
                try self.insts.append(self.alloc, .end_at_target);
            } else {
                try self.insts.append(self.alloc, .match);
            }
            self.subprogs.items[sub_i].start_pc = start_pc;
        }

        // Compute prefilter info
        const anchored_start = self.isAnchoredStart(root);
        const lit_pref = self.extractLiteralPrefix();
        const first_mask = if (lit_pref.len == 0 and !anchored_start) self.computeFirstByteMask(root) else null;

        return Compiled{
            .insts = try self.insts.toOwnedSlice(self.alloc),
            .literals = try self.literals.toOwnedSlice(self.alloc),
            .classes = try self.classes.toOwnedSlice(self.alloc),
            .subprogs = try self.subprogs.toOwnedSlice(self.alloc),
            .named_groups = try self.named_groups.toOwnedSlice(self.alloc),
            .num_groups = self.num_groups,
            .num_loop_slots = self.num_loop_slots,
            .num_rep_slots = self.num_rep_slots,
            .anchored_start = anchored_start,
            .literal_prefix_start = lit_pref.start,
            .literal_prefix_len = lit_pref.len,
            .first_byte_mask = first_mask,
        };
    }

    fn parseLiteralPattern(self: *Compiler) error{OutOfMemory}!NodeIdx {
        if (self.src.len == 0) return self.addNode(.empty);
        var items: std.ArrayList(NodeIdx) = .empty;
        defer items.deinit(self.alloc);
        var k: usize = 0;
        while (k < self.src.len) {
            const d = decodeUtf8(self.src, k);
            k += d.len;
            try items.append(self.alloc, try self.addNode(.{ .char = .{ .cp = d.cp, .icase = self.flags.case_insensitive } }));
        }
        if (items.items.len == 1) return items.items[0];
        const cs: u32 = @intCast(self.children.items.len);
        try self.children.appendSlice(self.alloc, items.items);
        return self.addNode(.{ .concat = .{ .start = cs, .len = @intCast(items.items.len) } });
    }

    fn skipComments(self: *Compiler) void {
        if (!self.flags.comments) return;
        while (self.pos < self.src.len) {
            const ch = self.src[self.pos];
            if (ch == ' ' or ch == '\t' or ch == '\n' or ch == '\r' or ch == 0x0C or ch == 0x0B) {
                self.pos += 1;
            } else if (ch == '#') {
                while (self.pos < self.src.len and self.src[self.pos] != '\n') self.pos += 1;
            } else break;
        }
    }

    fn parseAlt(self: *Compiler, stop_at_paren: bool) error{ PatternSyntax, OutOfMemory }!NodeIdx {
        if (self.depth >= max_depth) return self.fail("pattern nested too deeply");
        self.depth += 1;
        defer self.depth -= 1;

        var branches: std.ArrayList(NodeIdx) = .empty;
        defer branches.deinit(self.alloc);

        const saved_flags = self.flags;
        while (true) {
            const branch = try self.parseConcat(stop_at_paren);
            try branches.append(self.alloc, branch);
            self.skipComments();
            if (self.pos < self.src.len and self.src[self.pos] == '|') {
                self.pos += 1;
                self.flags = saved_flags;
                continue;
            }
            break;
        }
        if (branches.items.len == 1) return branches.items[0];
        const start: u32 = @intCast(self.children.items.len);
        try self.children.appendSlice(self.alloc, branches.items);
        return self.addNode(.{ .alt = .{ .start = start, .len = @intCast(branches.items.len) } });
    }

    fn parseConcat(self: *Compiler, stop_at_paren: bool) error{ PatternSyntax, OutOfMemory }!NodeIdx {
        var items: std.ArrayList(NodeIdx) = .empty;
        defer items.deinit(self.alloc);

        while (true) {
            self.skipComments();
            if (self.pos >= self.src.len) break;
            const ch = self.src[self.pos];
            if (ch == '|') break;
            if (ch == ')') {
                if (stop_at_paren) break;
                return self.fail("unmatched closing parenthesis");
            }
            if (ch == '*' or ch == '+' or ch == '?') {
                return self.fail("nothing to repeat");
            }
            const item = try self.parseQuantified();
            if (self.nodes.items[item] != .empty) {
                try items.append(self.alloc, item);
            }
        }
        if (items.items.len == 0) return self.addNode(.empty);
        if (items.items.len == 1) return items.items[0];
        const start: u32 = @intCast(self.children.items.len);
        try self.children.appendSlice(self.alloc, items.items);
        return self.addNode(.{ .concat = .{ .start = start, .len = @intCast(items.items.len) } });
    }

    fn parseQuantified(self: *Compiler) error{ PatternSyntax, OutOfMemory }!NodeIdx {
        var node = try self.parseAtom();
        // Check if atom was an inline flag-only directive (empty) - cannot be quantified
        while (true) {
            self.skipComments();
            if (self.pos >= self.src.len) break;
            const ch = self.src[self.pos];
            var min: u32 = 0;
            var max: ?u32 = null;
            if (ch == '*') {
                self.pos += 1;
                min = 0;
                max = null;
            } else if (ch == '+') {
                self.pos += 1;
                min = 1;
                max = null;
            } else if (ch == '?') {
                self.pos += 1;
                min = 0;
                max = 1;
            } else if (ch == '{') {
                const saved = self.pos;
                if (self.parseBraceQuantifier()) |q| {
                    min = q.min;
                    max = q.max;
                } else {
                    self.pos = saved;
                    break;
                }
            } else break;

            if (self.nodes.items[node] == .empty) return self.fail("nothing to repeat");

            var kind: RepeatKind = .greedy;
            if (self.pos < self.src.len) {
                if (self.src[self.pos] == '?') {
                    self.pos += 1;
                    kind = .lazy;
                } else if (self.src[self.pos] == '+') {
                    self.pos += 1;
                    kind = .possessive;
                }
            }
            node = try self.addNode(.{ .repeat = .{ .child = node, .min = min, .max = max, .kind = kind } });
        }
        return node;
    }

    fn parseBraceQuantifier(self: *Compiler) ?struct { min: u32, max: ?u32 } {
        var i = self.pos + 1;
        if (i >= self.src.len or !std.ascii.isDigit(self.src[i])) return null;
        var min: u32 = 0;
        while (i < self.src.len and std.ascii.isDigit(self.src[i])) : (i += 1) {
            min = std.math.mul(u32, min, 10) catch return null;
            min = std.math.add(u32, min, self.src[i] - '0') catch return null;
        }
        if (i < self.src.len and self.src[i] == '}') {
            self.pos = i + 1;
            return .{ .min = min, .max = min };
        }
        if (i < self.src.len and self.src[i] == ',') {
            i += 1;
            if (i < self.src.len and self.src[i] == '}') {
                self.pos = i + 1;
                return .{ .min = min, .max = null };
            }
            if (i >= self.src.len or !std.ascii.isDigit(self.src[i])) return null;
            var max: u32 = 0;
            while (i < self.src.len and std.ascii.isDigit(self.src[i])) : (i += 1) {
                max = std.math.mul(u32, max, 10) catch return null;
                max = std.math.add(u32, max, self.src[i] - '0') catch return null;
            }
            if (i < self.src.len and self.src[i] == '}') {
                if (max < min) return null;
                self.pos = i + 1;
                return .{ .min = min, .max = max };
            }
        }
        return null;
    }

    fn parseAtom(self: *Compiler) error{ PatternSyntax, OutOfMemory }!NodeIdx {
        const ch = self.src[self.pos];
        switch (ch) {
            '.' => {
                self.pos += 1;
                return self.addNode(.{ .any = .{ .dotall = self.flags.dotall, .unix_lines = self.flags.unix_lines } });
            },
            '^' => {
                self.pos += 1;
                return self.addNode(.{ .anchor = .{ .kind = .caret, .multiline = self.flags.multiline, .unix_lines = self.flags.unix_lines, .unicode = self.flags.unicode_char_class } });
            },
            '$' => {
                self.pos += 1;
                return self.addNode(.{ .anchor = .{ .kind = .dollar, .multiline = self.flags.multiline, .unix_lines = self.flags.unix_lines, .unicode = self.flags.unicode_char_class } });
            },
            '(' => return self.parseGroup(),
            '[' => {
                const idx = try self.parseCharClass();
                return self.addNode(.{ .class = .{ .idx = idx, .icase = self.flags.case_insensitive } });
            },
            '\\' => return self.parseEscape(),
            else => {
                const d = decodeUtf8(self.src, self.pos);
                self.pos += d.len;
                return self.addNode(.{ .char = .{ .cp = d.cp, .icase = self.flags.case_insensitive } });
            },
        }
    }

    fn parseGroup(self: *Compiler) error{ PatternSyntax, OutOfMemory }!NodeIdx {
        self.pos += 1; // consume '('
        const saved_flags = self.flags;

        if (self.pos < self.src.len and self.src[self.pos] == '?') {
            self.pos += 1;
            if (self.pos >= self.src.len) return self.fail("unclosed group");
            const next = self.src[self.pos];
            switch (next) {
                ':' => {
                    self.pos += 1;
                    const inner = try self.parseAlt(true);
                    self.flags = saved_flags;
                    if (self.pos >= self.src.len or self.src[self.pos] != ')') return self.fail("unclosed group");
                    self.pos += 1;
                    return inner;
                },
                '=' => {
                    self.pos += 1;
                    const inner = try self.parseAlt(true);
                    self.flags = saved_flags;
                    if (self.pos >= self.src.len or self.src[self.pos] != ')') return self.fail("unclosed lookahead");
                    self.pos += 1;
                    return self.addNode(.{ .lookaround = .{ .child = inner, .positive = true, .behind = false } });
                },
                '!' => {
                    self.pos += 1;
                    const inner = try self.parseAlt(true);
                    self.flags = saved_flags;
                    if (self.pos >= self.src.len or self.src[self.pos] != ')') return self.fail("unclosed lookahead");
                    self.pos += 1;
                    return self.addNode(.{ .lookaround = .{ .child = inner, .positive = false, .behind = false } });
                },
                '>' => {
                    self.pos += 1;
                    const inner = try self.parseAlt(true);
                    self.flags = saved_flags;
                    if (self.pos >= self.src.len or self.src[self.pos] != ')') return self.fail("unclosed atomic group");
                    self.pos += 1;
                    return self.addNode(.{ .atomic = .{ .child = inner } });
                },
                '#' => {
                    // Comment (?#...)
                    self.pos += 1;
                    while (self.pos < self.src.len and self.src[self.pos] != ')') {
                        if (self.src[self.pos] == '\\' and self.pos + 1 < self.src.len) self.pos += 1;
                        self.pos += 1;
                    }
                    if (self.pos >= self.src.len) return self.fail("unclosed comment");
                    self.pos += 1;
                    return self.addNode(.empty);
                },
                '<' => {
                    self.pos += 1;
                    if (self.pos >= self.src.len) return self.fail("unclosed group");
                    if (self.src[self.pos] == '=' or self.src[self.pos] == '!') {
                        const positive = self.src[self.pos] == '=';
                        self.pos += 1;
                        const inner = try self.parseAlt(true);
                        self.flags = saved_flags;
                        if (self.pos >= self.src.len or self.src[self.pos] != ')') return self.fail("unclosed lookbehind");
                        self.pos += 1;
                        return self.addNode(.{ .lookaround = .{ .child = inner, .positive = positive, .behind = true } });
                    }
                    // Named capturing group (?<name>...)
                    const name_start = self.pos;
                    while (self.pos < self.src.len and self.src[self.pos] != '>') self.pos += 1;
                    if (self.pos >= self.src.len or self.pos == name_start) return self.fail("invalid named group");
                    const name = self.src[name_start..self.pos];
                    self.pos += 1; // consume '>'
                    return self.parseCapturingBody(name, saved_flags);
                },
                'P' => {
                    self.pos += 1;
                    if (self.pos >= self.src.len) return self.fail("invalid (?P...) construct");
                    if (self.src[self.pos] == '<') {
                        self.pos += 1;
                        const name_start = self.pos;
                        while (self.pos < self.src.len and self.src[self.pos] != '>') self.pos += 1;
                        if (self.pos >= self.src.len or self.pos == name_start) return self.fail("invalid named group");
                        const name = self.src[name_start..self.pos];
                        self.pos += 1;
                        return self.parseCapturingBody(name, saved_flags);
                    } else if (self.src[self.pos] == '=') {
                        self.pos += 1;
                        const name_start = self.pos;
                        while (self.pos < self.src.len and self.src[self.pos] != ')') self.pos += 1;
                        if (self.pos >= self.src.len or self.pos == name_start) return self.fail("invalid named backref");
                        const name_len: u16 = @intCast(self.pos - name_start);
                        self.pos += 1;
                        return self.addNode(.{ .named_backref = .{ .name_start = @intCast(name_start), .name_len = name_len, .icase = self.flags.case_insensitive } });
                    }
                    return self.fail("invalid (?P...) construct");
                },
                else => {
                    // Inline flags (?imsxduU-imsxduU) or (?flags:...)
                    var adding = true;
                    var saw_flag = false;
                    while (self.pos < self.src.len) {
                        const fc = self.src[self.pos];
                        if (fc == '-') {
                            adding = false;
                            self.pos += 1;
                            continue;
                        }
                        if (fc == ')' or fc == ':') break;
                        saw_flag = true;
                        switch (fc) {
                            'i' => self.flags.case_insensitive = adding,
                            'm' => self.flags.multiline = adding,
                            's' => self.flags.dotall = adding,
                            'x' => self.flags.comments = adding,
                            'd' => self.flags.unix_lines = adding,
                            'u' => self.flags.unicode_case = adding,
                            'U' => self.flags.unicode_char_class = adding,
                            else => return self.fail("unknown inline flag"),
                        }
                        self.pos += 1;
                    }
                    if (!saw_flag or self.pos >= self.src.len) return self.fail("invalid inline flag group");
                    if (self.src[self.pos] == ')') {
                        self.pos += 1;
                        // Keep updated self.flags for the rest of the enclosing group!
                        return self.addNode(.empty);
                    }
                    // Scoped flags (?flags:...)
                    self.pos += 1; // consume ':'
                    const inner = try self.parseAlt(true);
                    self.flags = saved_flags;
                    if (self.pos >= self.src.len or self.src[self.pos] != ')') return self.fail("unclosed scoped flag group");
                    self.pos += 1;
                    return inner;
                },
            }
        }
        return self.parseCapturingBody(null, saved_flags);
    }

    fn parseCapturingBody(self: *Compiler, name: ?[]const u8, saved_flags: Flags) error{ PatternSyntax, OutOfMemory }!NodeIdx {
        self.num_groups += 1;
        if (self.num_groups > self.max_groups) return self.fail("too many capturing groups");
        const g = self.num_groups;
        if (name) |n| {
            const copy = try self.alloc.dupe(u8, n);
            try self.named_groups.append(self.alloc, .{ .name = copy, .index = g });
        }
        const inner = try self.parseAlt(true);
        self.flags = saved_flags;
        if (self.pos >= self.src.len or self.src[self.pos] != ')') return self.fail("unclosed capturing group");
        self.pos += 1;
        return self.addNode(.{ .capture = .{ .group = g, .child = inner } });
    }

    fn parseEscape(self: *Compiler) error{ PatternSyntax, OutOfMemory }!NodeIdx {
        self.pos += 1; // consume '\'
        if (self.pos >= self.src.len) return self.fail("trailing backslash");
        const ch = self.src[self.pos];
        self.pos += 1;
        switch (ch) {
            'Q' => {
                // Literal quote until \E or end
                const start = self.pos;
                const end = std.mem.indexOfPos(u8, self.src, start, "\\E") orelse self.src.len;
                const slice = self.src[start..end];
                self.pos = @min(self.src.len, end + 2);
                if (slice.len == 0) return self.addNode(.empty);
                var items: std.ArrayList(NodeIdx) = .empty;
                defer items.deinit(self.alloc);
                var k: usize = 0;
                while (k < slice.len) {
                    const d = decodeUtf8(slice, k);
                    k += d.len;
                    try items.append(self.alloc, try self.addNode(.{ .char = .{ .cp = d.cp, .icase = self.flags.case_insensitive } }));
                }
                if (items.items.len == 1) return items.items[0];
                const cs: u32 = @intCast(self.children.items.len);
                try self.children.appendSlice(self.alloc, items.items);
                return self.addNode(.{ .concat = .{ .start = cs, .len = @intCast(items.items.len) } });
            },
            'E' => return self.addNode(.empty),
            'd' => return self.addNode(.{ .builtin_class = .{ .kind = .digit, .negated = false, .unicode = self.flags.unicode_char_class } }),
            'D' => return self.addNode(.{ .builtin_class = .{ .kind = .digit, .negated = true, .unicode = self.flags.unicode_char_class } }),
            'w' => return self.addNode(.{ .builtin_class = .{ .kind = .word, .negated = false, .unicode = self.flags.unicode_char_class } }),
            'W' => return self.addNode(.{ .builtin_class = .{ .kind = .word, .negated = true, .unicode = self.flags.unicode_char_class } }),
            's' => return self.addNode(.{ .builtin_class = .{ .kind = .space, .negated = false, .unicode = self.flags.unicode_char_class } }),
            'S' => return self.addNode(.{ .builtin_class = .{ .kind = .space, .negated = true, .unicode = self.flags.unicode_char_class } }),
            'h' => return self.addNode(.{ .builtin_class = .{ .kind = .horiz_space, .negated = false, .unicode = true } }),
            'H' => return self.addNode(.{ .builtin_class = .{ .kind = .horiz_space, .negated = true, .unicode = true } }),
            'v' => return self.addNode(.{ .builtin_class = .{ .kind = .vert_space, .negated = false, .unicode = true } }),
            'V' => return self.addNode(.{ .builtin_class = .{ .kind = .vert_space, .negated = true, .unicode = true } }),
            'R' => return self.addNode(.linebreak),
            'A' => return self.addNode(.{ .anchor = .{ .kind = .text_start, .multiline = false, .unix_lines = false, .unicode = false } }),
            'z' => return self.addNode(.{ .anchor = .{ .kind = .text_end, .multiline = false, .unix_lines = false, .unicode = false } }),
            'Z' => return self.addNode(.{ .anchor = .{ .kind = .text_end_opt_nl, .multiline = false, .unix_lines = self.flags.unix_lines, .unicode = false } }),
            'G' => return self.addNode(.{ .anchor = .{ .kind = .match_start, .multiline = false, .unix_lines = false, .unicode = false } }),
            'b' => return self.addNode(.{ .anchor = .{ .kind = .word_boundary, .multiline = false, .unix_lines = false, .unicode = self.flags.unicode_char_class } }),
            'B' => return self.addNode(.{ .anchor = .{ .kind = .non_word_boundary, .multiline = false, .unix_lines = false, .unicode = self.flags.unicode_char_class } }),
            'p', 'P' => {
                const negated = ch == 'P';
                const prop = try self.parsePropName();
                var cls = CharClass{ .negated = negated, .has_non_ascii_or_props = true };
                // Fill ASCII bitmask for fast matching
                for (0..128) |b| {
                    if (matchProp(prop, @intCast(b), self.flags.case_insensitive)) {
                        cls.ascii[b >> 6] |= @as(u64, 1) << @as(u6, @truncate(b));
                    }
                }
                const props = try self.alloc.alloc(PropRef, 1);
                props[0] = .{ .kind = prop, .negated = false };
                cls.props = props;
                const idx: u32 = @intCast(self.classes.items.len);
                try self.classes.append(self.alloc, cls);
                return self.addNode(.{ .class = .{ .idx = idx, .icase = self.flags.case_insensitive } });
            },
            'k' => {
                if (self.pos < self.src.len and (self.src[self.pos] == '<' or self.src[self.pos] == '\'')) {
                    const delim: u8 = if (self.src[self.pos] == '<') '>' else '\'';
                    self.pos += 1;
                    const name_start = self.pos;
                    while (self.pos < self.src.len and self.src[self.pos] != delim) self.pos += 1;
                    if (self.pos >= self.src.len or self.pos == name_start) return self.fail("invalid named backreference");
                    const name_len: u16 = @intCast(self.pos - name_start);
                    self.pos += 1;
                    return self.addNode(.{ .named_backref = .{ .name_start = @intCast(name_start), .name_len = name_len, .icase = self.flags.case_insensitive } });
                }
                return self.fail("invalid \\k escape");
            },
            '1'...'9' => {
                var g: u32 = ch - '0';
                // Java rule: consume extra digits while result <= num_groups
                while (self.pos < self.src.len and std.ascii.isDigit(self.src[self.pos])) {
                    const ng = g * 10 + (self.src[self.pos] - '0');
                    if (ng > self.num_groups) break;
                    g = ng;
                    self.pos += 1;
                }
                return self.addNode(.{ .backref = .{ .group = @intCast(g), .icase = self.flags.case_insensitive } });
            },
            else => {
                const cp = try self.parseCharEscapeBody(ch);
                return self.addNode(.{ .char = .{ .cp = cp, .icase = self.flags.case_insensitive } });
            },
        }
    }

    fn parsePropName(self: *Compiler) error{PatternSyntax}!PropKind {
        var name: []const u8 = undefined;
        if (self.pos < self.src.len and self.src[self.pos] == '{') {
            self.pos += 1;
            const start = self.pos;
            while (self.pos < self.src.len and self.src[self.pos] != '}') self.pos += 1;
            if (self.pos >= self.src.len) return self.fail("unclosed \\p{...}");
            name = self.src[start..self.pos];
            self.pos += 1;
        } else if (self.pos < self.src.len) {
            name = self.src[self.pos .. self.pos + 1];
            self.pos += 1;
        } else return self.fail("incomplete \\p escape");
        return lookupProp(name) orelse self.fail("unknown Unicode/POSIX property");
    }

    fn parseHexDigits(self: *Compiler, count: usize) error{PatternSyntax}!u21 {
        if (self.pos + count > self.src.len) return self.fail("incomplete hex escape");
        var v: u32 = 0;
        for (self.src[self.pos .. self.pos + count]) |c| {
            const d = std.fmt.charToDigit(c, 16) catch return self.fail("invalid hex digit");
            v = (v << 4) | d;
        }
        self.pos += count;
        if (v > 0x10FFFF) return self.fail("codepoint out of range");
        return @intCast(v);
    }

    fn parseBracedHex(self: *Compiler) error{PatternSyntax}!u21 {
        self.pos += 1; // consume '{'
        const start = self.pos;
        var v: u32 = 0;
        while (self.pos < self.src.len and self.src[self.pos] != '}') : (self.pos += 1) {
            const d = std.fmt.charToDigit(self.src[self.pos], 16) catch return self.fail("invalid hex digit");
            v = (v << 4) | d;
            if (v > 0x10FFFF) return self.fail("codepoint out of range");
        }
        if (self.pos >= self.src.len or self.pos == start) return self.fail("unclosed hex escape");
        self.pos += 1;
        return @intCast(v);
    }

    fn parseCharEscapeBody(self: *Compiler, ch: u8) error{PatternSyntax}!u21 {
        return switch (ch) {
            'n' => '\n',
            'r' => '\r',
            't' => '\t',
            'f' => 0x0C,
            'a' => 0x07,
            'e' => 0x1B,
            'x' => {
                if (self.pos < self.src.len and self.src[self.pos] == '{') return self.parseBracedHex();
                return self.parseHexDigits(2);
            },
            'u' => {
                if (self.pos < self.src.len and self.src[self.pos] == '{') return self.parseBracedHex();
                return self.parseHexDigits(4);
            },
            '0' => {
                var v: u32 = 0;
                var n: usize = 0;
                while (self.pos < self.src.len and n < 3) : (n += 1) {
                    const c = self.src[self.pos];
                    if (c < '0' or c > '7') break;
                    const nv = v * 8 + (c - '0');
                    if (nv > 0xFF) break;
                    v = nv;
                    self.pos += 1;
                }
                return @intCast(v);
            },
            'o' => {
                if (self.pos >= self.src.len or self.src[self.pos] != '{') return self.fail("invalid \\o escape");
                self.pos += 1;
                var v: u32 = 0;
                while (self.pos < self.src.len and self.src[self.pos] != '}') : (self.pos += 1) {
                    const c = self.src[self.pos];
                    if (c < '0' or c > '7') return self.fail("invalid octal digit");
                    v = v * 8 + (c - '0');
                    if (v > 0x10FFFF) return self.fail("octal out of range");
                }
                if (self.pos >= self.src.len) return self.fail("unclosed \\o{...}");
                self.pos += 1;
                return @intCast(v);
            },
            'c' => {
                if (self.pos >= self.src.len) return self.fail("incomplete \\c escape");
                const c = self.src[self.pos];
                self.pos += 1;
                return @as(u21, c ^ 64);
            },
            else => {
                // Step back 1 byte if non-ASCII UTF-8 escaped
                if (ch >= 0x80) {
                    self.pos -= 1;
                    const d = decodeUtf8(self.src, self.pos);
                    self.pos += d.len;
                    return d.cp;
                }
                return ch;
            },
        };
    }

    fn setAsciiBit(ascii: *[2]u64, b: u7, icase: bool) void {
        ascii[b >> 6] |= @as(u64, 1) << @as(u6, @truncate(b));
        if (icase) {
            if (b >= 'A' and b <= 'Z') {
                const l: u7 = b + 32;
                ascii[l >> 6] |= @as(u64, 1) << @as(u6, @truncate(l));
            } else if (b >= 'a' and b <= 'z') {
                const u: u7 = b - 32;
                ascii[u >> 6] |= @as(u64, 1) << @as(u6, @truncate(u));
            }
        }
    }

    fn addClassRange(
        self: *Compiler,
        ascii: *[2]u64,
        ranges: *std.ArrayList(CpRange),
        lo: u21,
        hi: u21,
        has_non_ascii: *bool,
    ) error{OutOfMemory}!void {
        if (lo < 128) {
            const top: u21 = @min(hi, 127);
            var c = lo;
            while (c <= top) : (c += 1) setAsciiBit(ascii, @intCast(c), self.flags.case_insensitive);
        }
        if (hi >= 128) {
            has_non_ascii.* = true;
            try ranges.append(self.alloc, .{ .lo = @max(lo, 128), .hi = hi });
        }
    }

    fn addClassBuiltin(
        self: *Compiler,
        ascii: *[2]u64,
        props: *std.ArrayList(PropRef),
        kind: BuiltinClass,
        negated: bool,
        has_non_ascii: *bool,
    ) error{OutOfMemory}!void {
        const u = self.flags.unicode_char_class;
        for (0..128) |b| {
            const m = matchBuiltin(kind, @intCast(b), u);
            if (if (negated) !m else m) ascii[b >> 6] |= @as(u64, 1) << @as(u6, @truncate(b));
        }
        if (negated or u or kind == .horiz_space or kind == .vert_space) {
            has_non_ascii.* = true;
            const pk: PropKind = switch (kind) {
                .digit => if (u) .digit_nd else .posix_digit,
                .word => if (u) .word_unicode else .posix_alnum, // note '_' handled in ASCII; non-ASCII !u is false
                .space => if (u) .whitespace else .posix_space,
                .horiz_space => .whitespace,
                .vert_space => .whitespace,
            };
            if (!u and !negated and (kind == .digit or kind == .word or kind == .space)) {
                // Non-ASCII never matches ASCII \d/\w/\s
                return;
            }
            if (!u and negated and (kind == .digit or kind == .word or kind == .space)) {
                // Non-ASCII ALWAYS matches ASCII \D/\W/\S!
                try props.append(self.alloc, .{ .kind = .any_cp, .negated = false });
                return;
            }
            try props.append(self.alloc, .{ .kind = pk, .negated = negated });
        }
    }

    const ClassAtom = union(enum) {
        single: u21,
        multi,
    };

    fn parseClassAtom(
        self: *Compiler,
        ascii: *[2]u64,
        ranges: *std.ArrayList(CpRange),
        props: *std.ArrayList(PropRef),
        has_non_ascii: *bool,
    ) error{ PatternSyntax, OutOfMemory }!ClassAtom {
        const ch = self.src[self.pos];
        if (ch == '\\') {
            self.pos += 1;
            if (self.pos >= self.src.len) return self.fail("trailing backslash in class");
            const n = self.src[self.pos];
            self.pos += 1;
            switch (n) {
                'Q' => {
                    const start = self.pos;
                    const end = std.mem.indexOfPos(u8, self.src, start, "\\E") orelse self.src.len;
                    const slice = self.src[start..end];
                    self.pos = @min(self.src.len, end + 2);
                    var k: usize = 0;
                    while (k < slice.len) {
                        const d = decodeUtf8(slice, k);
                        k += d.len;
                        try self.addClassRange(ascii, ranges, d.cp, d.cp, has_non_ascii);
                    }
                    return .multi;
                },
                'E' => return .multi,
                'd' => {
                    try self.addClassBuiltin(ascii, props, .digit, false, has_non_ascii);
                    return .multi;
                },
                'D' => {
                    try self.addClassBuiltin(ascii, props, .digit, true, has_non_ascii);
                    return .multi;
                },
                'w' => {
                    try self.addClassBuiltin(ascii, props, .word, false, has_non_ascii);
                    return .multi;
                },
                'W' => {
                    try self.addClassBuiltin(ascii, props, .word, true, has_non_ascii);
                    return .multi;
                },
                's' => {
                    try self.addClassBuiltin(ascii, props, .space, false, has_non_ascii);
                    return .multi;
                },
                'S' => {
                    try self.addClassBuiltin(ascii, props, .space, true, has_non_ascii);
                    return .multi;
                },
                'h' => {
                    try self.addClassBuiltin(ascii, props, .horiz_space, false, has_non_ascii);
                    return .multi;
                },
                'H' => {
                    try self.addClassBuiltin(ascii, props, .horiz_space, true, has_non_ascii);
                    return .multi;
                },
                'v' => {
                    try self.addClassBuiltin(ascii, props, .vert_space, false, has_non_ascii);
                    return .multi;
                },
                'V' => {
                    try self.addClassBuiltin(ascii, props, .vert_space, true, has_non_ascii);
                    return .multi;
                },
                'p', 'P' => {
                    const neg = n == 'P';
                    const prop = try self.parsePropName();
                    for (0..128) |b| {
                        const m = matchProp(prop, @intCast(b), self.flags.case_insensitive);
                        if (if (neg) !m else m) ascii[b >> 6] |= @as(u64, 1) << @as(u6, @truncate(b));
                    }
                    has_non_ascii.* = true;
                    try props.append(self.alloc, .{ .kind = prop, .negated = neg });
                    return .multi;
                },
                'b' => return .{ .single = 0x08 }, // backspace inside [...]
                else => return .{ .single = try self.parseCharEscapeBody(n) },
            }
        }
        // POSIX [:name:] or [:^name:]
        if (ch == '[' and self.pos + 1 < self.src.len and self.src[self.pos + 1] == ':') {
            if (std.mem.indexOfPos(u8, self.src, self.pos + 2, ":]")) |close| {
                var pname = self.src[self.pos + 2 .. close];
                var neg = false;
                if (pname.len > 0 and pname[0] == '^') {
                    neg = true;
                    pname = pname[1..];
                }
                if (lookupProp(pname)) |prop| {
                    self.pos = close + 2;
                    for (0..128) |b| {
                        const m = matchProp(prop, @intCast(b), self.flags.case_insensitive);
                        if (if (neg) !m else m) ascii[b >> 6] |= @as(u64, 1) << @as(u6, @truncate(b));
                    }
                    has_non_ascii.* = true;
                    try props.append(self.alloc, .{ .kind = prop, .negated = neg });
                    return .multi;
                }
            }
        }
        const d = decodeUtf8(self.src, self.pos);
        self.pos += d.len;
        return .{ .single = d.cp };
    }

    fn parseCharClass(self: *Compiler) error{ PatternSyntax, OutOfMemory }!u32 {
        if (self.depth >= max_depth) return self.fail("character classes nested too deeply");
        self.depth += 1;
        defer self.depth -= 1;

        self.pos += 1; // consume '['
        var negated = false;
        if (self.pos < self.src.len and self.src[self.pos] == '^') {
            negated = true;
            self.pos += 1;
        }
        var ascii: [2]u64 = .{ 0, 0 };
        var ranges: std.ArrayList(CpRange) = .empty;
        errdefer ranges.deinit(self.alloc);
        var props: std.ArrayList(PropRef) = .empty;
        errdefer props.deinit(self.alloc);
        var intersections: std.ArrayList(u32) = .empty;
        errdefer intersections.deinit(self.alloc);
        var has_non_ascii = false;

        var first = true;
        while (self.pos < self.src.len) {
            if (self.src[self.pos] == ']' and !first) {
                self.pos += 1;
                const cls = CharClass{
                    .ascii = ascii,
                    .ranges = try ranges.toOwnedSlice(self.alloc),
                    .props = try props.toOwnedSlice(self.alloc),
                    .intersections = try intersections.toOwnedSlice(self.alloc),
                    .negated = negated,
                    .has_non_ascii_or_props = has_non_ascii,
                };
                const idx: u32 = @intCast(self.classes.items.len);
                try self.classes.append(self.alloc, cls);
                return idx;
            }
            first = false;

            // Java intersection: &&[...]
            if (self.pos + 2 < self.src.len and self.src[self.pos] == '&' and self.src[self.pos + 1] == '&' and self.src[self.pos + 2] == '[') {
                self.pos += 2;
                const sub_idx = try self.parseCharClass();
                try intersections.append(self.alloc, sub_idx);
                continue;
            }

            // Java nested class union: [...] (not [:...:])
            if (self.src[self.pos] == '[' and !(self.pos + 1 < self.src.len and self.src[self.pos + 1] == ':')) {
                const sub_idx = try self.parseCharClass();
                const sub = self.classes.items[sub_idx];
                if (!sub.negated and sub.intersections.len == 0) {
                    ascii[0] |= sub.ascii[0];
                    ascii[1] |= sub.ascii[1];
                    if (sub.ranges.len > 0) {
                        has_non_ascii = true;
                        try ranges.appendSlice(self.alloc, sub.ranges);
                    }
                    if (sub.props.len > 0) {
                        has_non_ascii = true;
                        try props.appendSlice(self.alloc, sub.props);
                    }
                } else {
                    // Fallback: treat sub-class via ASCII + ranges
                    for (0..128) |b| {
                        if (sub.matches(self.classes.items, @intCast(b), false, self.flags.case_insensitive)) {
                            ascii[b >> 6] |= @as(u64, 1) << @as(u6, @truncate(b));
                        }
                    }
                    has_non_ascii = true;
                }
                continue;
            }

            const atom = try self.parseClassAtom(&ascii, &ranges, &props, &has_non_ascii);
            switch (atom) {
                .multi => {},
                .single => |lo| {
                    if (self.pos + 1 < self.src.len and self.src[self.pos] == '-' and self.src[self.pos + 1] != ']') {
                        self.pos += 1; // consume '-'
                        const hi_atom = try self.parseClassAtom(&ascii, &ranges, &props, &has_non_ascii);
                        switch (hi_atom) {
                            .single => |hi| {
                                if (hi < lo) return self.fail("character class range out of order");
                                try self.addClassRange(&ascii, &ranges, lo, hi, &has_non_ascii);
                            },
                            .multi => {
                                // '-' treated as literal
                                try self.addClassRange(&ascii, &ranges, lo, lo, &has_non_ascii);
                                try self.addClassRange(&ascii, &ranges, '-', '-', &has_non_ascii);
                            },
                        }
                    } else {
                        try self.addClassRange(&ascii, &ranges, lo, lo, &has_non_ascii);
                    }
                },
            }
        }
        return self.fail("unclosed character class");
    }

    // ---------------------------------------------------------------- Codegen

    fn astBounds(self: *const Compiler, idx: NodeIdx) Bounds {
        return switch (self.nodes.items[idx]) {
            .empty, .anchor, .lookaround => .{ .min = 0, .max = 0 },
            .char, .any, .class, .builtin_class => .{ .min = 1, .max = 1 },
            .linebreak => .{ .min = 1, .max = 2 },
            .backref, .named_backref => .{ .min = 0, .max = null },
            .capture => |g| self.astBounds(g.child),
            .atomic => |a| self.astBounds(a.child),
            .concat => |c| {
                var min: usize = 0;
                var max: ?usize = 0;
                for (self.children.items[c.start .. c.start + c.len]) |ch| {
                    const b = self.astBounds(ch);
                    min +|= b.min;
                    if (max != null and b.max != null) {
                        max = max.? +| b.max.?;
                    } else max = null;
                }
                return .{ .min = min, .max = max };
            },
            .alt => |a| {
                var min: usize = std.math.maxInt(usize);
                var max: ?usize = 0;
                for (self.children.items[a.start .. a.start + a.len]) |ch| {
                    const b = self.astBounds(ch);
                    if (b.min < min) min = b.min;
                    if (max != null and b.max != null) {
                        max = @max(max.?, b.max.?);
                    } else max = null;
                }
                if (min == std.math.maxInt(usize)) min = 0;
                return .{ .min = min, .max = max };
            },
            .repeat => |r| {
                const cb = self.astBounds(r.child);
                const min = std.math.mul(usize, cb.min, r.min) catch std.math.maxInt(usize);
                const max: ?usize = if (r.max != null and cb.max != null)
                    (std.math.mul(usize, cb.max.?, r.max.?) catch null)
                else
                    null;
                return .{ .min = min, .max = max };
            },
        };
    }

    fn isAnchoredStart(self: *const Compiler, idx: NodeIdx) bool {
        return switch (self.nodes.items[idx]) {
            .anchor => |a| a.kind == .text_start or (a.kind == .caret and !a.multiline),
            .capture => |g| self.isAnchoredStart(g.child),
            .atomic => |a| self.isAnchoredStart(a.child),
            .concat => |c| c.len > 0 and self.isAnchoredStart(self.children.items[c.start]),
            .alt => |a| {
                if (a.len == 0) return false;
                for (self.children.items[a.start .. a.start + a.len]) |ch| {
                    if (!self.isAnchoredStart(ch)) return false;
                }
                return true;
            },
            else => false,
        };
    }

    fn extractLiteralPrefix(self: *const Compiler) struct { start: u32, len: u16 } {
        const start_inst: usize = 1; // right after save(0)
        if (start_inst >= self.insts.items.len) return .{ .start = 0, .len = 0 };
        return switch (self.insts.items[start_inst]) {
            .ascii_lit => |lit| if (!lit.icase and lit.len >= 1) .{ .start = lit.start, .len = lit.len } else .{ .start = 0, .len = 0 },
            else => .{ .start = 0, .len = 0 },
        };
    }

    fn addFirstBytes(self: *const Compiler, idx: NodeIdx, mask: *[4]u64) bool {
        // Returns true if finite first-byte set was determined (and cannot match empty)
        return switch (self.nodes.items[idx]) {
            .char => |c| {
                if (c.cp < 128) {
                    const b: u8 = @intCast(c.cp);
                    setByteBit(mask, b);
                    if (c.icase) {
                        if (b >= 'A' and b <= 'Z') setByteBit(mask, b + 32);
                        if (b >= 'a' and b <= 'z') setByteBit(mask, b - 32);
                    }
                    return true;
                }
                if (c.icase) return false;
                var buf: [4]u8 = undefined;
                const n = std.unicode.utf8Encode(c.cp, &buf) catch return false;
                _ = n;
                setByteBit(mask, buf[0]);
                return true;
            },
            .class => |cl| {
                const cls = self.classes.items[cl.idx];
                if (cls.negated or cls.has_non_ascii_or_props or cls.intersections.len > 0) return false;
                mask[0] |= cls.ascii[0];
                mask[1] |= cls.ascii[1];
                return true;
            },
            .builtin_class => |bc| {
                if (bc.negated or bc.unicode) return false;
                for (0..128) |b| {
                    if (matchBuiltin(bc.kind, @intCast(b), false)) setByteBit(mask, @intCast(b));
                }
                return true;
            },
            .capture => |g| self.addFirstBytes(g.child, mask),
            .atomic => |a| self.addFirstBytes(a.child, mask),
            .concat => |c| {
                if (c.len == 0) return false;
                // Skip leading zero-width assertions if any
                for (self.children.items[c.start .. c.start + c.len]) |ch| {
                    switch (self.nodes.items[ch]) {
                        .anchor, .lookaround, .empty => continue,
                        else => return self.addFirstBytes(ch, mask),
                    }
                }
                return false;
            },
            .alt => |a| {
                if (a.len == 0) return false;
                for (self.children.items[a.start .. a.start + a.len]) |ch| {
                    if (!self.addFirstBytes(ch, mask)) return false;
                }
                return true;
            },
            .repeat => |r| if (r.min >= 1) self.addFirstBytes(r.child, mask) else false,
            else => false,
        };
    }

    fn computeFirstByteMask(self: *const Compiler, root: NodeIdx) ?[4]u64 {
        var mask: [4]u64 = .{ 0, 0, 0, 0 };
        if (self.addFirstBytes(root, &mask)) {
            if ((mask[0] | mask[1] | mask[2] | mask[3]) != 0) return mask;
        }
        return null;
    }

    fn setByteBit(mask: *[4]u64, b: u8) void {
        mask[b >> 6] |= @as(u64, 1) << @as(u6, @truncate(b));
    }

    fn astCanMatchEmpty(self: *const Compiler, idx: NodeIdx) bool {
        return self.astBounds(idx).min == 0;
    }

    fn astSimpleSize(self: *const Compiler, idx: NodeIdx) usize {
        return switch (self.nodes.items[idx]) {
            .empty => 0,
            .char, .any, .class, .builtin_class, .linebreak, .anchor, .backref, .named_backref, .lookaround => 1,
            .capture => |g| 2 + self.astSimpleSize(g.child),
            .atomic => |a| 2 + self.astSimpleSize(a.child),
            .concat => |c| {
                var sum: usize = 0;
                for (self.children.items[c.start .. c.start + c.len]) |ch| sum +|= self.astSimpleSize(ch);
                return sum;
            },
            .alt => |a| {
                var sum: usize = a.len * 2;
                for (self.children.items[a.start .. a.start + a.len]) |ch| sum +|= self.astSimpleSize(ch);
                return sum;
            },
            .repeat => 100,
        };
    }

    fn emitNode(self: *Compiler, idx: NodeIdx) error{ PatternSyntax, OutOfMemory }!void {
        switch (self.nodes.items[idx]) {
            .empty => {},
            .char => |c| {
                if (c.cp < 128) {
                    const start: u32 = @intCast(self.literals.items.len);
                    try self.literals.append(self.alloc, @intCast(c.cp));
                    try self.insts.append(self.alloc, .{ .ascii_lit = .{ .start = start, .len = 1, .icase = c.icase } });
                } else {
                    try self.insts.append(self.alloc, .{ .char = .{ .cp = c.cp, .icase = c.icase } });
                }
            },
            .any => |a| try self.insts.append(self.alloc, .{ .any = .{ .dotall = a.dotall, .unix_lines = a.unix_lines } }),
            .class => |cl| try self.insts.append(self.alloc, .{ .class = .{ .idx = cl.idx, .icase = cl.icase } }),
            .builtin_class => |bc| try self.insts.append(self.alloc, .{ .builtin_class = .{ .kind = bc.kind, .negated = bc.negated, .unicode = bc.unicode } }),
            .linebreak => try self.insts.append(self.alloc, .linebreak),
            .anchor => |a| try self.insts.append(self.alloc, .{ .anchor = .{ .kind = a.kind, .multiline = a.multiline, .unix_lines = a.unix_lines, .unicode = a.unicode } }),
            .backref => |br| {
                if (br.group == 0 or br.group > self.num_groups) return self.fail("invalid backreference");
                try self.insts.append(self.alloc, .{ .backref = .{ .group = br.group, .icase = br.icase } });
            },
            .named_backref => |nb| {
                const name = self.src[nb.name_start .. nb.name_start + nb.name_len];
                var found: ?u32 = null;
                for (self.named_groups.items) |ng| {
                    if (std.mem.eql(u8, ng.name, name)) {
                        found = ng.index;
                        break;
                    }
                }
                const g = found orelse return self.fail("unknown named backreference");
                try self.insts.append(self.alloc, .{ .backref = .{ .group = @intCast(g), .icase = nb.icase } });
            },
            .concat => |c| {
                const slice = self.children.items[c.start .. c.start + c.len];
                var i: usize = 0;
                while (i < slice.len) {
                    // Coalesce consecutive ASCII char literals with same icase flag into one ascii_lit!
                    if (self.nodes.items[slice[i]] == .char and self.nodes.items[slice[i]].char.cp < 128) {
                        const ic = self.nodes.items[slice[i]].char.icase;
                        const lit_start: u32 = @intCast(self.literals.items.len);
                        var lit_len: u16 = 0;
                        while (i < slice.len and lit_len < std.math.maxInt(u16)) {
                            const n = self.nodes.items[slice[i]];
                            if (n == .char and n.char.cp < 128 and n.char.icase == ic) {
                                try self.literals.append(self.alloc, @intCast(n.char.cp));
                                lit_len += 1;
                                i += 1;
                            } else break;
                        }
                        try self.insts.append(self.alloc, .{ .ascii_lit = .{ .start = lit_start, .len = lit_len, .icase = ic } });
                    } else {
                        try self.emitNode(slice[i]);
                        i += 1;
                    }
                }
            },
            .alt => |a| {
                const slice = self.children.items[a.start .. a.start + a.len];
                var jumps: std.ArrayList(usize) = .empty;
                defer jumps.deinit(self.alloc);
                for (slice, 0..) |branch, bi| {
                    if (bi + 1 < slice.len) {
                        const split_pc = self.insts.items.len;
                        try self.insts.append(self.alloc, .{ .split = .{ .primary = @intCast(split_pc + 1), .secondary = 0 } });
                        try self.emitNode(branch);
                        try jumps.append(self.alloc, self.insts.items.len);
                        try self.insts.append(self.alloc, .{ .jump = 0 });
                        self.insts.items[split_pc].split.secondary = @intCast(self.insts.items.len);
                    } else {
                        try self.emitNode(branch);
                    }
                }
                const end_pc: u32 = @intCast(self.insts.items.len);
                for (jumps.items) |jpc| self.insts.items[jpc] = .{ .jump = end_pc };
            },
            .capture => |g| {
                try self.insts.append(self.alloc, .{ .save = @intCast(2 * g.group) });
                try self.emitNode(g.child);
                try self.insts.append(self.alloc, .{ .save = @intCast(2 * g.group + 1) });
            },
            .atomic => |a| {
                try self.insts.append(self.alloc, .mark_push);
                try self.emitNode(a.child);
                try self.insts.append(self.alloc, .mark_cut);
            },
            .lookaround => |la| {
                const sub_idx: u32 = @intCast(self.subprogs.items.len);
                const bounds = self.astBounds(la.child);
                try self.subprogs.append(self.alloc, .{
                    .start_pc = 0,
                    .min_chars = bounds.min,
                    .max_chars = bounds.max,
                });
                try self.pending_subs.append(self.alloc, .{ .child = la.child, .behind = la.behind });
                try self.insts.append(self.alloc, .{ .lookaround = .{ .sub_idx = sub_idx, .positive = la.positive, .behind = la.behind } });
            },
            .repeat => |r| {
                const possessive = r.kind == .possessive;
                const lazy = r.kind == .lazy;
                if (possessive) try self.insts.append(self.alloc, .mark_push);
                try self.emitRepeat(r.child, r.min, r.max, lazy);
                if (possessive) try self.insts.append(self.alloc, .mark_cut);
            },
        }
    }

    fn emitRepeat(self: *Compiler, child: NodeIdx, min: u32, max: ?u32, lazy: bool) error{ PatternSyntax, OutOfMemory }!void {
        if (max != null and max.? == 0) return;

        // Fast unrolled cases for common *, +, ?, and small {n,m}
        if (min == 0 and max == null) {
            // e*
            const split_pc = self.insts.items.len;
            try self.insts.append(self.alloc, .{ .split = .{ .primary = 0, .secondary = 0 } });
            const body_pc: u32 = @intCast(self.insts.items.len);
            const need_guard = self.astCanMatchEmpty(child);
            const slot: u16 = if (need_guard) blk: {
                const s = self.num_loop_slots;
                self.num_loop_slots +|= 1;
                try self.insts.append(self.alloc, .{ .loop_save = s });
                break :blk s;
            } else 0;
            try self.emitNode(child);
            if (need_guard) {
                const check_pc = self.insts.items.len;
                try self.insts.append(self.alloc, .{ .loop_check = .{ .slot = slot, .target = 0 } });
                try self.insts.append(self.alloc, .{ .jump = @intCast(split_pc) });
                const exit_pc: u32 = @intCast(self.insts.items.len);
                self.insts.items[check_pc].loop_check.target = exit_pc;
                self.insts.items[split_pc] = if (lazy)
                    .{ .split = .{ .primary = exit_pc, .secondary = body_pc } }
                else
                    .{ .split = .{ .primary = body_pc, .secondary = exit_pc } };
            } else {
                try self.insts.append(self.alloc, .{ .jump = @intCast(split_pc) });
                const exit_pc: u32 = @intCast(self.insts.items.len);
                self.insts.items[split_pc] = if (lazy)
                    .{ .split = .{ .primary = exit_pc, .secondary = body_pc } }
                else
                    .{ .split = .{ .primary = body_pc, .secondary = exit_pc } };
            }
            return;
        }

        if (min == 1 and max == null) {
            // e+
            const body_pc: u32 = @intCast(self.insts.items.len);
            const need_guard = self.astCanMatchEmpty(child);
            const slot: u16 = if (need_guard) blk: {
                const s = self.num_loop_slots;
                self.num_loop_slots +|= 1;
                try self.insts.append(self.alloc, .{ .loop_save = s });
                break :blk s;
            } else 0;
            try self.emitNode(child);
            if (need_guard) {
                const check_pc = self.insts.items.len;
                try self.insts.append(self.alloc, .{ .loop_check = .{ .slot = slot, .target = 0 } });
                const split_pc = self.insts.items.len;
                try self.insts.append(self.alloc, .{ .split = .{ .primary = 0, .secondary = 0 } });
                const exit_pc: u32 = @intCast(self.insts.items.len);
                self.insts.items[check_pc].loop_check.target = exit_pc;
                self.insts.items[split_pc] = if (lazy)
                    .{ .split = .{ .primary = exit_pc, .secondary = body_pc } }
                else
                    .{ .split = .{ .primary = body_pc, .secondary = exit_pc } };
            } else {
                const split_pc = self.insts.items.len;
                const exit_pc: u32 = @intCast(split_pc + 1);
                try self.insts.append(self.alloc, if (lazy)
                    .{ .split = .{ .primary = exit_pc, .secondary = body_pc } }
                else
                    .{ .split = .{ .primary = body_pc, .secondary = exit_pc } });
            }
            return;
        }

        if (min == 0 and max != null and max.? == 1) {
            // e?
            const split_pc = self.insts.items.len;
            try self.insts.append(self.alloc, .{ .split = .{ .primary = 0, .secondary = 0 } });
            const body_pc: u32 = @intCast(self.insts.items.len);
            try self.emitNode(child);
            const exit_pc: u32 = @intCast(self.insts.items.len);
            self.insts.items[split_pc] = if (lazy)
                .{ .split = .{ .primary = exit_pc, .secondary = body_pc } }
            else
                .{ .split = .{ .primary = body_pc, .secondary = exit_pc } };
            return;
        }

        // Small bounded unroll
        const csize = self.astSimpleSize(child);
        if (max != null and max.? <= 16 and csize * max.? <= 64) {
            var k: u32 = 0;
            while (k < min) : (k += 1) try self.emitNode(child);
            while (k < max.?) : (k += 1) {
                const split_pc = self.insts.items.len;
                try self.insts.append(self.alloc, .{ .split = .{ .primary = 0, .secondary = 0 } });
                const body_pc: u32 = @intCast(self.insts.items.len);
                try self.emitNode(child);
                const exit_pc: u32 = @intCast(self.insts.items.len);
                self.insts.items[split_pc] = if (lazy)
                    .{ .split = .{ .primary = exit_pc, .secondary = body_pc } }
                else
                    .{ .split = .{ .primary = body_pc, .secondary = exit_pc } };
            }
            return;
        }

        // General counter-based {min, max} loop
        const rslot = self.num_rep_slots;
        self.num_rep_slots +|= 1;
        try self.insts.append(self.alloc, .{ .rep_reset = rslot });
        const loop_pc: u32 = @intCast(self.insts.items.len);

        // If count < min, jump directly to mandatory body
        var lt_pc: ?usize = null;
        if (min > 0) {
            lt_pc = self.insts.items.len;
            try self.insts.append(self.alloc, .{ .rep_lt = .{ .slot = rslot, .limit = min, .target = 0 } });
        }

        // If max != null and count >= max, jump to exit
        var ge_pc: ?usize = null;
        if (max) |m| {
            ge_pc = self.insts.items.len;
            try self.insts.append(self.alloc, .{ .rep_ge = .{ .slot = rslot, .limit = m, .target = 0 } });
        }

        // Optional iteration: split(opt_body, exit)
        const split_pc = self.insts.items.len;
        try self.insts.append(self.alloc, .{ .split = .{ .primary = 0, .secondary = 0 } });
        const opt_body_pc: u32 = @intCast(self.insts.items.len);

        const need_guard = self.astCanMatchEmpty(child);
        const lslot: u16 = if (need_guard) blk: {
            const s = self.num_loop_slots;
            self.num_loop_slots +|= 1;
            try self.insts.append(self.alloc, .{ .loop_save = s });
            break :blk s;
        } else 0;
        const body_pc: u32 = @intCast(self.insts.items.len);
        if (lt_pc) |p| self.insts.items[p].rep_lt.target = body_pc;

        try self.emitNode(child);
        try self.insts.append(self.alloc, .{ .rep_inc = rslot });

        var check_pc: ?usize = null;
        if (need_guard) {
            // Only apply zero-width loop check after min iterations
            if (min > 0) {
                try self.insts.append(self.alloc, .{ .rep_lt = .{ .slot = rslot, .limit = min + 1, .target = loop_pc } });
            }
            check_pc = self.insts.items.len;
            try self.insts.append(self.alloc, .{ .loop_check = .{ .slot = lslot, .target = 0 } });
        }
        try self.insts.append(self.alloc, .{ .jump = loop_pc });

        const exit_pc: u32 = @intCast(self.insts.items.len);
        if (ge_pc) |p| self.insts.items[p].rep_ge.target = exit_pc;
        if (check_pc) |p| self.insts.items[p].loop_check.target = exit_pc;
        self.insts.items[split_pc] = if (lazy)
            .{ .split = .{ .primary = exit_pc, .secondary = opt_body_pc } }
        else
            .{ .split = .{ .primary = opt_body_pc, .secondary = exit_pc } };
    }
};

// ---------------------------------------------------------------- VM Executor

const Choice = struct {
    pc: u32,
    pos: usize,
    cap_undo_len: u32,
    loop_undo_len: u32,
    rep_undo_len: u32,
    mark_depth: u32,
};

const CapUndo = struct { slot: u16, prev: usize };
const RepUndo = struct { slot: u16, prev: u32 };

fn StackBuf(comptime T: type, comptime inline_cap: usize) type {
    return struct {
        inline_buf: [inline_cap]T = undefined,
        heap: std.ArrayList(T) = .empty,
        len: usize = 0,
        using_heap: bool = false,

        const Self = @This();

        fn deinit(self: *Self, alloc: Allocator) void {
            if (self.using_heap) self.heap.deinit(alloc);
        }

        fn push(self: *Self, alloc: Allocator, item: T) error{OutOfMemory}!void {
            if (!self.using_heap) {
                if (self.len < inline_cap) {
                    self.inline_buf[self.len] = item;
                    self.len += 1;
                    return;
                }
                try self.heap.ensureTotalCapacity(alloc, inline_cap * 2);
                self.heap.appendSliceAssumeCapacity(self.inline_buf[0..self.len]);
                self.using_heap = true;
            }
            try self.heap.append(alloc, item);
            self.len += 1;
        }

        fn pop(self: *Self) T {
            self.len -= 1;
            if (self.using_heap) return self.heap.pop().?;
            return self.inline_buf[self.len];
        }

        fn truncate(self: *Self, new_len: usize) void {
            self.len = new_len;
            if (self.using_heap) self.heap.items.len = new_len;
        }
    };
}

const VM = struct {
    prog: *const Compiled,
    subject: []const u8,
    match_start: usize,
    mode: MatchMode,
    step_limit: u32,
    steps: u32 = 0,
    alloc: Allocator = std.heap.smp_allocator,

    // Scratch state for captures, loops, reps
    caps: []usize = &.{},
    caps_inline: [130]usize = undefined,
    caps_heap: ?[]usize = null,

    loop_pos: []usize = &.{},
    loop_inline: [32]usize = undefined,
    loop_heap: ?[]usize = null,

    rep_cnt: []u32 = &.{},
    rep_inline: [16]u32 = undefined,
    rep_heap: ?[]u32 = null,

    fn init(prog: *const Compiled, subject: []const u8, match_start: usize, mode: MatchMode, step_limit: u32) VM {
        return .{
            .prog = prog,
            .subject = subject,
            .match_start = match_start,
            .mode = mode,
            .step_limit = step_limit,
        };
    }

    fn deinit(self: *VM) void {
        if (self.caps_heap) |h| self.alloc.free(h);
        if (self.loop_heap) |h| self.alloc.free(h);
        if (self.rep_heap) |h| self.alloc.free(h);
    }

    fn prepareSlots(self: *VM) error{OutOfMemory}!void {
        const ncaps = 2 * (@as(usize, self.prog.num_groups) + 1);
        if (ncaps <= self.caps_inline.len) {
            self.caps = self.caps_inline[0..ncaps];
        } else {
            const h = try self.alloc.alloc(usize, ncaps);
            self.caps_heap = h;
            self.caps = h;
        }
        const nloops: usize = self.prog.num_loop_slots;
        if (nloops <= self.loop_inline.len) {
            self.loop_pos = self.loop_inline[0..nloops];
        } else {
            const h = try self.alloc.alloc(usize, nloops);
            self.loop_heap = h;
            self.loop_pos = h;
        }
        const nreps: usize = self.prog.num_rep_slots;
        if (nreps <= self.rep_inline.len) {
            self.rep_cnt = self.rep_inline[0..nreps];
        } else {
            const h = try self.alloc.alloc(u32, nreps);
            self.rep_heap = h;
            self.rep_cnt = h;
        }
    }

    fn exec(self: *VM, ovector: []usize) MatchError!bool {
        try self.prepareSlots();
        const s = self.subject;

        if (self.mode != .find) {
            @memset(self.caps, unset);
            @memset(self.loop_pos, unset);
            @memset(self.rep_cnt, 0);
            if (try self.runFrom(0, self.match_start, if (self.mode == .full) s.len else null)) {
                @memcpy(ovector, self.caps);
                return true;
            }
            return false;
        }

        // Unanchored find
        var try_pos = self.match_start;
        if (self.prog.anchored_start) {
            if (try_pos != 0) return false;
            @memset(self.caps, unset);
            @memset(self.loop_pos, unset);
            @memset(self.rep_cnt, 0);
            if (try self.runFrom(0, 0, null)) {
                @memcpy(ovector, self.caps);
                return true;
            }
            return false;
        }

        while (try_pos <= s.len) {
            // Fast prefilter skip
            if (self.prog.literal_prefix_len > 0) {
                const prefix = self.prog.literals[self.prog.literal_prefix_start .. self.prog.literal_prefix_start + self.prog.literal_prefix_len];
                const found = std.mem.indexOfPos(u8, s, try_pos, prefix) orelse return false;
                try_pos = found;
            } else if (self.prog.first_byte_mask) |mask| {
                while (try_pos < s.len) {
                    const b = s[try_pos];
                    if (((mask[b >> 6] >> @as(u6, @truncate(b))) & 1) != 0) break;
                    try_pos += 1;
                }
                if (try_pos >= s.len) return false;
            }

            @memset(self.caps, unset);
            @memset(self.loop_pos, unset);
            @memset(self.rep_cnt, 0);
            if (try self.runFrom(0, try_pos, null)) {
                @memcpy(ovector, self.caps);
                return true;
            }
            if (try_pos == s.len) break;
            const d = decodeUtf8(s, try_pos);
            try_pos += d.len;
        }
        return false;
    }

    fn checkAnchor(self: *const VM, kind: AnchorKind, multiline: bool, unix_lines: bool, unicode: bool, pos: usize) bool {
        const s = self.subject;
        return switch (kind) {
            .text_start => pos == 0,
            .text_end => pos == s.len,
            .match_start => pos == self.match_start,
            .text_end_opt_nl => blk: {
                if (pos == s.len) break :blk true;
                if (pos + 1 == s.len and isLineTerm(s[pos], unix_lines)) break :blk true;
                if (!unix_lines and pos + 2 == s.len and s[pos] == '\r' and s[pos + 1] == '\n') break :blk true;
                if (!unix_lines) {
                    const d = decodeUtf8(s, pos);
                    if (!d.invalid and pos + d.len == s.len and isLineTerm(d.cp, false)) break :blk true;
                }
                break :blk false;
            },
            .caret => blk: {
                if (pos == 0) break :blk true;
                if (!multiline or pos == s.len) break :blk false;
                const prev = prevUtf8Pos(s, pos);
                const d = decodeUtf8(s, prev);
                if (d.invalid) break :blk false;
                if (!unix_lines and d.cp == '\r' and pos < s.len and s[pos] == '\n') break :blk false;
                break :blk isLineTerm(d.cp, unix_lines);
            },
            .dollar => blk: {
                if (pos == s.len) break :blk true;
                const d = decodeUtf8(s, pos);
                if (d.invalid) break :blk false;
                if (multiline) {
                    if (!unix_lines and d.cp == '\n' and pos > 0 and s[pos - 1] == '\r') break :blk false;
                    break :blk isLineTerm(d.cp, unix_lines);
                }
                // Non-multiline $: matches before final line terminator (Java/PCRE default)
                if (pos + d.len == s.len and isLineTerm(d.cp, unix_lines)) break :blk true;
                if (!unix_lines and d.cp == '\r' and pos + 2 == s.len and s[pos + 1] == '\n') break :blk true;
                break :blk false;
            },
            .word_boundary, .non_word_boundary => blk: {
                const left_word = if (pos > 0) w: {
                    const prev = prevUtf8Pos(s, pos);
                    const d = decodeUtf8(s, prev);
                    break :w !d.invalid and isWordChar(d.cp, unicode);
                } else false;
                const right_word = if (pos < s.len) w: {
                    const d = decodeUtf8(s, pos);
                    break :w !d.invalid and isWordChar(d.cp, unicode);
                } else false;
                const is_b = left_word != right_word;
                break :blk if (kind == .word_boundary) is_b else !is_b;
            },
        };
    }

    fn runFrom(self: *VM, start_pc: u32, start_pos: usize, required_end: ?usize) MatchError!bool {
        const insts = self.prog.insts;
        const s = self.subject;

        var choices = StackBuf(Choice, 64){};
        defer choices.deinit(self.alloc);
        var cap_undo = StackBuf(CapUndo, 64){};
        defer cap_undo.deinit(self.alloc);
        var loop_undo = StackBuf(CapUndo, 32){};
        defer loop_undo.deinit(self.alloc);
        var rep_undo = StackBuf(RepUndo, 32){};
        defer rep_undo.deinit(self.alloc);
        var marks = StackBuf(usize, 16){};
        defer marks.deinit(self.alloc);

        var pc: u32 = start_pc;
        var pos: usize = start_pos;

        while (true) {
            self.steps += 1;
            if (self.steps > self.step_limit) return error.MatchLimitExceeded;

            var matched = true;
            switch (insts[pc]) {
                .ascii_lit => |lit| {
                    const end = pos + lit.len;
                    if (end > s.len) {
                        matched = false;
                    } else {
                        const target = self.prog.literals[lit.start .. lit.start + lit.len];
                        if (!lit.icase) {
                            matched = std.mem.eql(u8, s[pos..end], target);
                        } else {
                            matched = std.ascii.eqlIgnoreCase(s[pos..end], target);
                        }
                        if (matched) {
                            pos = end;
                            pc += 1;
                        }
                    }
                },
                .char => |c| {
                    if (pos >= s.len) {
                        matched = false;
                    } else {
                        const d = decodeUtf8(s, pos);
                        if (!d.invalid and cpEq(d.cp, c.cp, c.icase)) {
                            pos += d.len;
                            pc += 1;
                        } else matched = false;
                    }
                },
                .any => |a| {
                    if (pos >= s.len) {
                        matched = false;
                    } else {
                        const d = decodeUtf8(s, pos);
                        if (a.dotall or d.invalid or !isLineTerm(d.cp, a.unix_lines)) {
                            pos += d.len;
                            pc += 1;
                        } else matched = false;
                    }
                },
                .class => |cl| {
                    if (pos >= s.len) {
                        matched = false;
                    } else {
                        const d = decodeUtf8(s, pos);
                        if (self.prog.classes[cl.idx].matches(self.prog.classes, d.cp, d.invalid, cl.icase)) {
                            pos += d.len;
                            pc += 1;
                        } else matched = false;
                    }
                },
                .builtin_class => |bc| {
                    if (pos >= s.len) {
                        matched = false;
                    } else {
                        const d = decodeUtf8(s, pos);
                        const hit = !d.invalid and matchBuiltin(bc.kind, d.cp, bc.unicode);
                        if (if (bc.negated) !hit else hit) {
                            pos += d.len;
                            pc += 1;
                        } else matched = false;
                    }
                },
                .linebreak => {
                    if (pos >= s.len) {
                        matched = false;
                    } else if (s[pos] == '\r' and pos + 1 < s.len and s[pos + 1] == '\n') {
                        pos += 2;
                        pc += 1;
                    } else {
                        const d = decodeUtf8(s, pos);
                        if (!d.invalid and isVertSpace(d.cp)) {
                            pos += d.len;
                            pc += 1;
                        } else matched = false;
                    }
                },
                .anchor => |a| {
                    if (self.checkAnchor(a.kind, a.multiline, a.unix_lines, a.unicode, pos)) {
                        pc += 1;
                    } else matched = false;
                },
                .jump => |target| {
                    pc = target;
                },
                .split => |sp| {
                    try choices.push(self.alloc, .{
                        .pc = sp.secondary,
                        .pos = pos,
                        .cap_undo_len = @intCast(cap_undo.len),
                        .loop_undo_len = @intCast(loop_undo.len),
                        .rep_undo_len = @intCast(rep_undo.len),
                        .mark_depth = @intCast(marks.len),
                    });
                    pc = sp.primary;
                },
                .save => |slot| {
                    try cap_undo.push(self.alloc, .{ .slot = slot, .prev = self.caps[slot] });
                    self.caps[slot] = pos;
                    pc += 1;
                },
                .backref => |br| {
                    const g_start = self.caps[2 * @as(usize, br.group)];
                    const g_end = self.caps[2 * @as(usize, br.group) + 1];
                    if (g_start == unset or g_end == unset) {
                        matched = false;
                    } else {
                        const ref = s[g_start..g_end];
                        if (!br.icase) {
                            if (pos + ref.len <= s.len and std.mem.eql(u8, s[pos .. pos + ref.len], ref)) {
                                pos += ref.len;
                                pc += 1;
                            } else matched = false;
                        } else {
                            var ri: usize = 0;
                            var pi: usize = pos;
                            while (ri < ref.len) {
                                if (pi >= s.len) {
                                    matched = false;
                                    break;
                                }
                                const dr = decodeUtf8(ref, ri);
                                const dp = decodeUtf8(s, pi);
                                if (dr.invalid != dp.invalid or (!dr.invalid and !cpEq(dr.cp, dp.cp, true)) or (dr.invalid and ref[ri] != s[pi])) {
                                    matched = false;
                                    break;
                                }
                                ri += dr.len;
                                pi += dp.len;
                            }
                            if (matched) {
                                pos = pi;
                                pc += 1;
                            }
                        }
                    }
                },
                .loop_save => |slot| {
                    try loop_undo.push(self.alloc, .{ .slot = slot, .prev = self.loop_pos[slot] });
                    self.loop_pos[slot] = pos;
                    pc += 1;
                },
                .loop_check => |lc| {
                    if (self.loop_pos[lc.slot] == pos) {
                        pc = lc.target;
                    } else {
                        pc += 1;
                    }
                },
                .rep_reset => |slot| {
                    try rep_undo.push(self.alloc, .{ .slot = slot, .prev = self.rep_cnt[slot] });
                    self.rep_cnt[slot] = 0;
                    pc += 1;
                },
                .rep_inc => |slot| {
                    try rep_undo.push(self.alloc, .{ .slot = slot, .prev = self.rep_cnt[slot] });
                    self.rep_cnt[slot] += 1;
                    pc += 1;
                },
                .rep_lt => |rl| {
                    if (self.rep_cnt[rl.slot] < rl.limit) pc = rl.target else pc += 1;
                },
                .rep_ge => |rg| {
                    if (self.rep_cnt[rg.slot] >= rg.limit) pc = rg.target else pc += 1;
                },
                .mark_push => {
                    try marks.push(self.alloc, choices.len);
                    pc += 1;
                },
                .mark_cut => {
                    const saved_choices = marks.pop();
                    choices.truncate(saved_choices);
                    pc += 1;
                },
                .lookaround => |la| {
                    const sub = self.prog.subprogs[la.sub_idx];
                    // Save current captures in case subprogram modifies them and we backtrack or it's negative
                    var snap_inline: [130]usize = undefined;
                    const snap_heap: ?[]usize = if (self.caps.len > snap_inline.len) try self.alloc.alloc(usize, self.caps.len) else null;
                    defer if (snap_heap) |h| self.alloc.free(h);
                    const snap: []usize = snap_heap orelse snap_inline[0..self.caps.len];
                    @memcpy(snap, self.caps);

                    var sub_ok = false;
                    if (!la.behind) {
                        sub_ok = try self.runFrom(sub.start_pc, pos, null);
                    } else {
                        // Lookbehind: find candidate start positions backwards by codepoints
                        var cand = pos;
                        var chars: usize = 0;
                        var ok_min = true;
                        while (chars < sub.min_chars) : (chars += 1) {
                            if (cand == 0) {
                                ok_min = false;
                                break;
                            }
                            cand = prevUtf8Pos(s, cand);
                        }
                        if (ok_min) {
                            while (true) {
                                @memcpy(self.caps, snap);
                                if (try self.runFrom(sub.start_pc, cand, pos)) {
                                    sub_ok = true;
                                    break;
                                }
                                if (cand == 0) break;
                                if (sub.max_chars) |mx| {
                                    if (chars >= mx) break;
                                }
                                cand = prevUtf8Pos(s, cand);
                                chars += 1;
                            }
                        }
                    }

                    const passed = if (la.positive) sub_ok else !sub_ok;
                    if (!passed or !la.positive) {
                        @memcpy(self.caps, snap);
                    } else {
                        // Record undo entries for any captures changed by positive lookaround
                        for (self.caps, snap, 0..) |cur, old, si| {
                            if (cur != old) {
                                try cap_undo.push(self.alloc, .{ .slot = @intCast(si), .prev = old });
                            }
                        }
                    }
                    if (passed) {
                        pc += 1;
                    } else matched = false;
                },
                .end_at_target => {
                    if (required_end != null and pos == required_end.?) {
                        return true;
                    }
                    matched = false;
                },
                .match => {
                    if (required_end == null or pos == required_end.?) {
                        return true;
                    }
                    matched = false;
                },
            }

            if (!matched) {
                if (choices.len == 0) return false;
                const ch = choices.pop();
                while (cap_undo.len > ch.cap_undo_len) {
                    const u = cap_undo.pop();
                    self.caps[u.slot] = u.prev;
                }
                while (loop_undo.len > ch.loop_undo_len) {
                    const u = loop_undo.pop();
                    self.loop_pos[u.slot] = u.prev;
                }
                while (rep_undo.len > ch.rep_undo_len) {
                    const u = rep_undo.pop();
                    self.rep_cnt[u.slot] = u.prev;
                }
                marks.truncate(ch.mark_depth);
                pc = ch.pc;
                pos = ch.pos;
            }
        }
    }
};

// ---------------------------------------------------------------- Tests

test "regex_engine basics, groups, quantifiers, lazy, possessive, atomic" {
    const alloc = std.testing.allocator;
    var ov: [16]usize = undefined;

    {
        var re = try Compiled.compile(alloc, "(a)(b)?(c)", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("ac", 0, .full, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 0), ov[0]);
        try std.testing.expectEqual(@as(usize, 2), ov[1]);
        try std.testing.expectEqual(@as(usize, 0), ov[2]);
        try std.testing.expectEqual(@as(usize, 1), ov[3]);
        try std.testing.expectEqual(unset, ov[4]);
        try std.testing.expectEqual(unset, ov[5]);
        try std.testing.expectEqual(@as(usize, 1), ov[6]);
        try std.testing.expectEqual(@as(usize, 2), ov[7]);
    }

    // Lazy vs greedy
    {
        var re = try Compiled.compile(alloc, "a.+?b", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("a1b2b", 0, .find, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 0), ov[0]);
        try std.testing.expectEqual(@as(usize, 3), ov[1]);
    }

    // Possessive & atomic group
    {
        var re = try Compiled.compile(alloc, "a++a", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(!try re.match("aaa", 0, .full, &ov, 10000));
    }
    {
        var re = try Compiled.compile(alloc, "(?>a+)a", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(!try re.match("aaa", 0, .full, &ov, 10000));
    }
}

test "regex_engine backrefs, named groups, lookahead, variable lookbehind" {
    const alloc = std.testing.allocator;
    var ov: [16]usize = undefined;

    // Named group + backref
    {
        var re = try Compiled.compile(alloc, "(?<word>\\w+)=\\k<word>", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expectEqual(@as(?u32, 1), re.groupNumber("word"));
        try std.testing.expect(try re.match("foo=foo", 0, .full, &ov, 10000));
        try std.testing.expect(!try re.match("foo=bar", 0, .full, &ov, 10000));
    }

    // Variable-length lookbehind from tern/varv/md.clj!
    {
        var re = try Compiled.compile(alloc, "(?<=^|[\\s\\-('\"{])~[^~]+~(?=$|[\\s\\-.,;:!?')}\\[\"\\\\])", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("~code~", 0, .find, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 0), ov[0]);
        try std.testing.expectEqual(@as(usize, 6), ov[1]);
        try std.testing.expect(try re.match("a (~code~).", 0, .find, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 3), ov[0]);
        try std.testing.expectEqual(@as(usize, 9), ov[1]);
        try std.testing.expect(!try re.match("a~code~b", 0, .find, &ov, 10000));
    }

    // Backtick code span with backref + lookbehind + lookahead from tern/varv/md.clj!
    {
        var re = try Compiled.compile(alloc, "(?<!`)(`+)(?!`)(.+?)(?<!`)\\1(?!`)", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("see ``a`b`` end", 0, .find, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 4), ov[0]);
        try std.testing.expectEqual(@as(usize, 11), ov[1]);
        try std.testing.expectEqualStrings("a`b", "see ``a`b`` end"[ov[4]..ov[5]]);
    }

    // skal/errors.clj negative lookbehind + \Q...\E
    {
        var re = try Compiled.compile(alloc, "(?<![^\\s|(;&^])\\Qfoo\\E(?![^\\s|);&])", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("echo foo bar", 0, .find, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 5), ov[0]);
        try std.testing.expect(!try re.match("foobar", 0, .find, &ov, 10000));
    }
}

test "regex_engine unicode classes, nested class unions, inline flags, invalid utf8, step limit" {
    const alloc = std.testing.allocator;
    var ov: [8]usize = undefined;

    // Unicode \p{L} + Vim word edge from tern/src/vim/search.zig
    {
        var re = try Compiled.compile(alloc, "(?<![\\p{L}\\p{N}_])(?=[\\p{L}\\p{N}_])caf\\x{e9}(?<=[\\p{L}\\p{N}_])(?![\\p{L}\\p{N}_])", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("au caf\xc3\xa9!", 0, .find, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 3), ov[0]);
        try std.testing.expectEqual(@as(usize, 8), ov[1]);
    }

    // Nested class union [a-c[x-z]] and intersection [a-z&&[^bc]]
    {
        var re = try Compiled.compile(alloc, "[a-c[x-z]]+", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("azby", 0, .full, &ov, 10000));
        try std.testing.expect(!try re.match("ad", 0, .full, &ov, 10000));
    }
    {
        var re = try Compiled.compile(alloc, "[a-z&&[^bc]]+", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("adef", 0, .full, &ov, 10000));
        try std.testing.expect(!try re.match("ab", 0, .full, &ov, 10000));
    }

    // Inline flags (?i), (?m), (?s), (?x)
    {
        var re = try Compiled.compile(alloc, "(?ix) foo # comment\n bar", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expect(try re.match("FoObAr", 0, .full, &ov, 10000));
    }

    // Invalid UTF-8 tolerance
    {
        var re = try Compiled.compile(alloc, "i.", .{}, 64, null);
        defer re.deinit(alloc);
        const bad = [_]u8{ 'h', 0xFF, 'i', 0xC3, '\n' };
        try std.testing.expect(try re.match(&bad, 0, .find, &ov, 10000));
        try std.testing.expectEqual(@as(usize, 2), ov[0]);
        try std.testing.expectEqual(@as(usize, 4), ov[1]);
    }

    // Catastrophic backtracking step limit
    {
        var re = try Compiled.compile(alloc, "(a+)+b", .{}, 64, null);
        defer re.deinit(alloc);
        try std.testing.expectError(error.MatchLimitExceeded, re.match("aaaaaaaaaaaaaaaaaaaaaaaaa!", 0, .full, &ov, 5000));
    }
}
