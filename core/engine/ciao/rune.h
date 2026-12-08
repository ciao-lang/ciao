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

/* (private) */
extern const char rune_lowtbl[]; /* ASCII code class (runes 0x00..0x7F) */

/* (private) */
int rune_lookup_class(int c); /* classes for rune >0x7F */

static inline int get_rune_class(c_rune_t c) {
  return (c <= 0x7F ? rune_lowtbl[c] : rune_lookup_class(c));
}

/* Get next rune R and code class TYP from char pointer CP.  CP is
   moved to the next rune. Invalid encoding moves the pointer 1 byte
   and assigns TYP=RUNETY_INVALID. */
#define NextRune(CP, R, TYP) ({ \
  R=CP[0]; \
  if (R <= 0x7F) { /* fast case */ \
    CP++; TYP=rune_lowtbl[R]; \
  } else { \
    CP=next_rune_((unsigned char)R, CP, &R, &TYP); \
  } \
})

#define NextRuneByte(X,I) ({ \
  X=(unsigned char)cp[I]; if (((X)&0xC0)!=0x80) goto invalid;       \
})

/* Rune range          | UTF8 byte sequence (base 2)
   --------------------+--------------------------------------
   0000 0000-0000 007F | 0xxxxxxx
   0000 0080-0000 07FF | 110xxxxx 10xxxxxx
   0000 0800-0000 FFFF | 1110xxxx 10xxxxxx 10xxxxxx
   0001 0000-0010 FFFF | 11110xxx 10xxxxxx 10xxxxxx 10xxxxxx
*/

/* (private) */
/* Continue get next rune (assume b0>=0x80) and code class.
   return next cp */
static inline 
const unsigned char *next_rune_(unsigned char b0,
                                const unsigned char *cp,
                                c_rune_t *r, int *typ) {
  unsigned char b1,b2,b3;
  c_rune_t r_;
  if (b0 <= 0xBF) { /* 1 byte, invalid */
    goto invalid;
  } else if (b0 <= 0xDF) { /* 2 bytes */
    NextRuneByte(b1, 1);
    r_ = ((b0&0x1F)<<6)|(b1&0x3F);
    if (r_ < 0x80) goto invalid;
    cp+=2;
  } else if (b0 <= 0xEF) { /* 3 bytes */
    NextRuneByte(b1, 1);
    NextRuneByte(b2, 2);
    r_ = ((b0&0xF)<<12)|((b1&0x3F)<<6)|(b2&0x3F);
    if (r_ < 0x800) goto invalid;
    cp+=3;
  } else if (b0 <= 0xF7) { /* % 4 bytes */
    NextRuneByte(b1, 1);
    NextRuneByte(b2, 2);
    NextRuneByte(b3, 3);
    r_ = ((b0&0x7)<<18)|((b1&0x3F)<<12)|((b2&0x3F)<<6)|(b3&0x3F);
    if (r_ < 0x10000) goto invalid;
    cp+=4;
  } else { /* invalid */
    goto invalid;
  }
  *r = r_;
  *typ = rune_lookup_class(r_);
  return cp;
 invalid:
  *r = b0; *typ = RUNETY_INVALID; cp++;
  return cp+1;
}

/* --------------------------------------------------------------------------- */
/* UTF-8 with the bytes that are not valid UTF-8 kept: such a byte B
   (0x80..0xFF) is the rune RUNE_BYTE_ESCAPE+B (a lone low surrogate,
   which valid UTF-8 never encodes), and encoding that rune gives B
   back, so that any byte sequence decodes and encodes again to itself
   (as Python's surrogateescape). */

#define RUNE_BYTE_ESCAPE 0xDC00

/* Decode the rune at CP (N > 0 bytes available) into *R; returns the
   number of bytes it takes (1 for a byte that is not valid UTF-8:
   a bad sequence, an overlong form, a surrogate, or a rune above
   0x10FFFF) */
static inline int rune_utf8_decode(const unsigned char *cp, size_t n, c_rune_t *r) {
  unsigned char b0 = cp[0];
  c_rune_t r_;
  int len;
  if (b0 <= 0x7F) { *r = b0; return 1; }
  if (b0 >= 0xC2 && b0 <= 0xDF) { len = 2; r_ = b0 & 0x1F; }
  else if (b0 >= 0xE0 && b0 <= 0xEF) { len = 3; r_ = b0 & 0x0F; }
  else if (b0 >= 0xF0 && b0 <= 0xF4) { len = 4; r_ = b0 & 0x07; }
  else goto escape;
  if ((size_t)len > n) goto escape;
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
  if (r >= RUNE_BYTE_ESCAPE + 0x80 && r <= RUNE_BYTE_ESCAPE + 0xFF) {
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

#endif /* _CIAO_RUNE_H */

