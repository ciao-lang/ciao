/*
 *  rune.h
 *
 *  Runes (Unicode code points) support for Ciao
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_RUNE_H
#define _CIAO_RUNE_H

typedef int32_t c_rune_t;

#define RUNETY_EOF -1
#define RUNETY_LAYOUT 0
#define RUNETY_LOWERCASE 1
#define RUNETY_UPPERCASE 2
#define RUNETY_DIGIT 3
#define RUNETY_SYMBOL 4
#define RUNETY_PUNCT 5
#define RUNETY_IDCONT 6 /* 'solo' if first, name continuation otherwise */
#define RUNETY_INVALID 7
/* Classes of the table beyond ASCII (PIP 0112); the reader sees them
   as one of the above (see rune_lookup_class) */
#define RUNETY_EOL 8 /* line terminators (NEL, LS, PS) */
#define RUNETY_MARK 9 /* combining marks, ZWNJ, ZWJ: continue a name, never start a token */
#define RUNETY_SOLO 10 /* symbols that form atoms on their own */
#define RUNETY_OPEN 11 /* opening brackets */
#define RUNETY_CLOSE 12 /* closing brackets */

/* (private) */
extern const char rune_lowtbl[]; /* ASCII code class (runes 0x00..0x7F) */

/* (private) */
int rune_lookup_class(int c); /* classes for rune >0x7F */
int rune_table_class(int c); /* class in the table for rune >0x7F */

/* The closing bracket of the opening bracket c, or -1 */
int rune_close_bracket(int c);
/* The opening bracket of the closing bracket c, or -1 */
int rune_open_bracket(int c);
/* The closing quote of the opening quote c beyond ASCII, or -1 */
int rune_close_quote(int c);
/* The opening quote of the closing quote c beyond ASCII, or -1 */
int rune_open_quote(int c);

/* A character of Pattern_Syntax (UAX #31) */
int rune_is_pattern_syntax(c_rune_t c);

/* A line terminator (PIP 0112, 4.4.1): LF, VT, FF, CR, NEL, LS, PS */
static inline int rune_is_line_end(c_rune_t c) {
  return (unsigned)(c - 0xa) <= 0xd - 0xa || c == 0x85 || c == 0x2028 || c == 0x2029;
}

/* A bidirectional override or isolate (U+202A..202E, U+2066..2069),
   rejected outside escapes as a Trojan Source defence (PIP 0112) */
static inline int rune_is_bidi_override(c_rune_t c) {
  return (c >= 0x202A && c <= 0x202E) || (c >= 0x2066 && c <= 0x2069);
}

/* The version of Unicode of the tables, e.g. "18.0.0" */
extern const char rune_unicode_version[];

static inline int get_rune_class(c_rune_t c) {
  return (c <= 0x7F ? rune_lowtbl[c] : rune_lookup_class(c));
}

/* --------------------------------------------------------------------------- */
/* UTF-8 with the bytes that are not valid UTF-8 kept: such a byte B
   (0x80..0xFF) is the rune RUNE_BYTE_ESCAPE+B (a lone low surrogate,
   which valid UTF-8 never encodes), and encoding that rune gives B
   back, so that any byte sequence decodes and encodes again to itself
   (as Python's surrogateescape). */

#define RUNE_BYTE_ESCAPE 0xDC00

/* R is the rune of a byte that is not valid UTF-8 */
static inline int rune_is_byte_escape(c_rune_t r) {
  return r >= RUNE_BYTE_ESCAPE + 0x80 && r <= RUNE_BYTE_ESCAPE + 0xFF;
}

/* The length of the sequence that the byte B0 starts (1 for a byte
   that cannot start one) */
static inline int rune_utf8_len(unsigned char b0) {
  if (b0 >= 0xC2 && b0 <= 0xDF) return 2;
  if (b0 >= 0xE0 && b0 <= 0xEF) return 3;
  if (b0 >= 0xF0 && b0 <= 0xF4) return 4;
  return 1;
}

/* Decode the rune at CP (N > 0 bytes available) into *R; returns the
   number of bytes it takes (1 for a byte that is not valid UTF-8:
   a bad sequence, an overlong form, a surrogate, or a rune above
   0x10FFFF) */
static inline int rune_utf8_decode(const unsigned char *cp, size_t n, c_rune_t *r) {
  unsigned char b0 = cp[0];
  c_rune_t r_;
  int len;
  if (b0 <= 0x7F) { *r = b0; return 1; }
  len = rune_utf8_len(b0);
  if (len == 1 || (size_t)len > n) goto escape;
  r_ = b0 & (0x7F >> len);
  for (int i = 1; i < len; i++) {
    if ((cp[i] & 0xC0) != 0x80) goto escape;
    r_ = (r_ << 6) | (cp[i] & 0x3F);
  }
  if ((len == 3 && r_ < 0x800) || (len == 4 && r_ < 0x10000) ||
      (r_ >= 0xD800 && r_ <= 0xDFFF) || r_ > 0x10FFFF) goto escape;
  *r = r_;
  return len;
 escape:
  *r = RUNE_BYTE_ESCAPE + b0;
  return 1;
}

/* Encode the rune R into BUF (4 bytes); returns its length, or 0 if
   R is not a rune that has an encoding (negative, above 0x10FFFF, or
   a surrogate other than an escaped byte) */
static inline int rune_utf8_encode(c_rune_t r, unsigned char *buf) {
  if (r < 0) return 0;
  if (r <= 0x7F) { buf[0] = r; return 1; }
  if (r <= 0x7FF) {
    buf[0] = 0xC0 | (r >> 6); buf[1] = 0x80 | (r & 0x3F); return 2;
  }
  if (rune_is_byte_escape(r)) {
    buf[0] = r - RUNE_BYTE_ESCAPE; return 1;
  }
  if (r >= 0xD800 && r <= 0xDFFF) return 0;
  if (r <= 0xFFFF) {
    buf[0] = 0xE0 | (r >> 12); buf[1] = 0x80 | ((r >> 6) & 0x3F);
    buf[2] = 0x80 | (r & 0x3F); return 3;
  }
  if (r <= 0x10FFFF) {
    buf[0] = 0xF0 | (r >> 18); buf[1] = 0x80 | ((r >> 12) & 0x3F);
    buf[2] = 0x80 | ((r >> 6) & 0x3F); buf[3] = 0x80 | (r & 0x3F); return 4;
  }
  return 0;
}

/* Get the next rune R and its class TYP from the NUL-terminated
   string at CP (in UTF-8, see rune_utf8_decode()), and move CP past
   it.  The rune of a byte that is not valid UTF-8 has the class
   RUNETY_INVALID.  (The terminator is not a continuation byte, so no
   decoding reads past it.) */
#define NextRune(CP, R, TYP) ({ \
  R=CP[0]; \
  if (R <= 0x7F) { /* fast case */ \
    CP++; TYP=rune_lowtbl[R]; \
  } else { \
    CP += rune_utf8_decode(CP, 4, &R); \
    TYP = rune_is_byte_escape(R) ? RUNETY_INVALID : rune_lookup_class(R); \
  } \
})

#endif /* _CIAO_RUNE_H */

