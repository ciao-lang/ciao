/*
 *  unicode_gen.c
 *
 *  Generation of Unicode data for Ciao (C part)
 *
 *  Copyright (c) 2020 Jose F. Morales
 */

#include <stdio.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#define MAX_CODE_POINT 0x110000

/* Category (a subset) */
#define UCAT_Sx_or_Px      2 /* S* or P* other than Ps and Pe */
#define UCAT_No            3
#define UCAT_Lu            4
#define UCAT_Mn_or_Mc      5
#define UCAT_Ps            6
#define UCAT_Pe            7
/* (Pi and Pf are in UCAT_Sx_or_Px; for the quote pairs) */
char tbl_quote[MAX_CODE_POINT]; /* 1 for Pi, 2 for Pf */
/* Derived properties */
#define UCAT_XID_Start     8
#define UCAT_XID_Continue 16

/* --------------------------------------------------------------------------- */

char tbl_prop[MAX_CODE_POINT]; // character category and properties

static inline int get_tbl_cat(int c) {
  return tbl_prop[c] & 7;
}

static inline int has_tbl_prop(int c, int p) {
  return (tbl_prop[c] & p) != 0;
}

int read_unicode_data() {
  char line[1024];
  size_t rlen, len;
  char *s[16];
  FILE *f;
  f = fopen("UnicodeData.txt", "r");
  if (f == NULL) return 0;

  while (fgets(line, 1024, f) != NULL) {
    //printf("Retrieved line: %s", line);
    char *k = line;
    int i;
    for (i=0; i<14; i++) {
      s[i] = k;
      k = strchr(k, ';');
      //printf("field at %p\n", k);
      *k=0;
      //printf("field %d: %s |\n", i, s[i]);
      k++;
    }
    s[i] = k;
    // for (int i=0; i<=14; i++) {
    //   printf("field %d: %s |", i, s[i]);
    // }
    int code = (int)strtol(s[0],NULL,16);
    char *category = s[2];
    if (strcmp(category, "Sm")==0 ||
        strcmp(category, "Sc")==0 ||
        strcmp(category, "Sk")==0 ||
        strcmp(category, "So")==0 ||
        strcmp(category, "Pc")==0 ||
        strcmp(category, "Pd")==0 ||
        strcmp(category, "Pi")==0 ||
        strcmp(category, "Pf")==0 ||
        strcmp(category, "Po")==0) {
      tbl_prop[code] = UCAT_Sx_or_Px;
      //printf("%x %s SWI=%d\n", code, s[2], tbl_swi[code]);
    }
    if (strcmp(category, "Pi")==0) tbl_quote[code] = 1;
    if (strcmp(category, "Pf")==0) tbl_quote[code] = 2;
    if (strcmp(category, "Ps")==0) {
      tbl_prop[code] = UCAT_Ps;
    }
    if (strcmp(category, "Pe")==0) {
      tbl_prop[code] = UCAT_Pe;
    }
    if (strcmp(category, "Mn")==0 ||
        strcmp(category, "Mc")==0) {
      tbl_prop[code] = UCAT_Mn_or_Mc;
    }
    if (strcmp(category, "No")==0) {
      tbl_prop[code] = UCAT_No;
    }
    if (strcmp(category, "Lu")==0) {
      tbl_prop[code] = UCAT_Lu;
    }
    //printf("%d %s %d\n", code, s[2], tbl_swi[code]);
    //if (code >= 128) printf("%d %s\n", tbl_swi[code], s[2]);
  }

  fclose(f);
  return 1;
}

int read_derived_properties() {
  char line[1024];
  size_t rlen, len;
  char *s[16];
  FILE *f;
  int c=0;
  f = fopen("DerivedCoreProperties.txt", "r");
  if (f == NULL) return 0;

  while (fgets(line, 1024, f) != NULL) {
    //printf("Retrieved line: %s", line);
    char *semicolon = strchr(line, ';');
    if (semicolon == NULL) continue;
    char *prop = semicolon+1;
    if (*prop == ' ') prop++;
    char *prop_end = strchr(prop, ' ');
    if (prop_end == NULL) continue;
    *prop_end = 0;

    char *code1 = line;
    char *point = strchr(line, '.');
    if (point >= semicolon) point = NULL;
    char *code2 = NULL;
    if (point && point[0]=='.' && point[1]=='.') {
      *point = 0;
      code2 = point+2;
    }
    char *blank = strchr(line, ' ');
    if (blank == NULL || blank >= semicolon) blank = semicolon;
    *blank = 0;

    int range1 = (int)strtol(code1,NULL,16);
    int range2;
    if (code2 != NULL) {
      range2 =  (int)strtol(code2,NULL,16);
    } else {
      range2 = range1;
    }

    int bit = 0;
    if (strcmp(prop, "XID_Start") == 0) {
      bit = UCAT_XID_Start;
    } else if (strcmp(prop, "XID_Continue") == 0) {
      bit = UCAT_XID_Continue;
    }
    if (bit) {
      for (int i=range1; i<=range2; i++) {
        tbl_prop[i]|=bit;
      }
    }
  }

  fclose(f);
  return 1;
}

/* Bracket pairs: the Ps/Pe pairs of BidiMirroring.txt (PIP 0112,
   4.3.1), sorted by the opening rune */
#define MAX_PAIRS 256
int pair_open[MAX_PAIRS];
int pair_close[MAX_PAIRS];
int pair_count;
/* Quote pairs: the Pi/Pf pairs of BidiMirroring.txt and the two of
   PIP 0112 (4.3.2) that are not there, sorted by the opening rune */
int quote_open[MAX_PAIRS];
int quote_close[MAX_PAIRS];
int quote_count;

static void add_quote_pair(int a, int b) {
  int j = quote_count++;
  for (; j>0 && quote_open[j-1]>a; j--) {
    quote_open[j] = quote_open[j-1];
    quote_close[j] = quote_close[j-1];
  }
  quote_open[j] = a;
  quote_close[j] = b;
}

int read_bidi_mirroring(void) {
  char line[1024];
  FILE *f;
  f = fopen("BidiMirroring.txt", "r");
  if (f == NULL) return 0;
  pair_count = 0;
  quote_count = 0;
  add_quote_pair(0x2018, 0x2019); /* ‘’ (not mirrored) */
  add_quote_pair(0x201C, 0x201D); /* “” (not mirrored) */
  while (fgets(line, 1024, f) != NULL) {
    char *end;
    if (line[0] == '#') continue;
    int a = (int)strtol(line, &end, 16);
    if (end == line || *end != ';') continue;
    int b = (int)strtol(end+1, NULL, 16);
    if (tbl_quote[a] == 1 && tbl_quote[b] == 2) {
      if (quote_count == MAX_PAIRS) {
        fprintf(stderr, "error: more than %d quote pairs\n", MAX_PAIRS);
        fclose(f);
        return 0;
      }
      add_quote_pair(a, b);
      continue;
    }
    if (get_tbl_cat(a) != UCAT_Ps || get_tbl_cat(b) != UCAT_Pe) continue;
    if (pair_count == MAX_PAIRS) {
      fprintf(stderr, "error: more than %d bracket pairs\n", MAX_PAIRS);
      fclose(f);
      return 0;
    }
    pair_open[pair_count] = a;
    pair_close[pair_count] = b;
    pair_count++;
  }
  fclose(f);
  /* sort by the opening rune (insertion sort, few pairs) */
  for (int i=1; i<pair_count; i++) {
    int a = pair_open[i], b = pair_close[i], j = i;
    for (; j>0 && pair_open[j-1]>a; j--) {
      pair_open[j] = pair_open[j-1];
      pair_close[j] = pair_close[j-1];
    }
    pair_open[j] = a;
    pair_close[j] = b;
  }
  return 1;
}

int read_unicode_db() {
  for (int i=0; i<MAX_CODE_POINT; i++) {
    tbl_prop[i] = 0;
    tbl_quote[i] = 0;
  }
  return read_unicode_data() && read_derived_properties() &&
    read_bidi_mirroring();
}

/* --------------------------------------------------------------------------- */
/* Classification for Ciao source code */

/* Rune classes, keep synchronized with engine/ciao/rune.h! */
#define RUNETY_LAYOUT 0 /* layout (Pattern_White_Space) */
#define RUNETY_LOWERCASE 1 /* first char for atoms (XID_Start and not "Lu" category) */
#define RUNETY_UPPERCASE 2 /* first char for variables (XID_Start and "Lu" category) */
#define RUNETY_DIGIT 3
#define RUNETY_SYMBOL 4 /* symbols (any of "S*" or "P*" unicode category) */
#define RUNETY_PUNCT 5
#define RUNETY_IDCONT 6 /* rest of chars identifier char not included above (XID_Continue + "No" category" - XID_Start) */
#define RUNETY_INVALID 7 /* invalid */
#define RUNETY_EOL 8 /* line terminators beyond ASCII (NEL, LS, PS) */
#define RUNETY_MARK 9 /* combining marks ("Mn" and "Mc", XID_Continue), ZWNJ, ZWJ */
#define RUNETY_SOLO 10 /* symbols ("S*" and "P*" but "Ps" and "Pe") */
#define RUNETY_OPEN 11 /* opening brackets ("Ps") */
#define RUNETY_CLOSE 12 /* closing brackets ("Pe") */

char rune_lowtbl[128]; /* */
char rune_class[MAX_CODE_POINT];
int max_rune;

/* Pattern_White_Space (UAX #31; immutable): TAB, LF, VT, FF, CR,
   space, NEL, LRM, RLM, LS, PS; the other spaces (e.g. NBSP) are not
   layout */
static int is_pattern_white_space(int c) {
  return (c >= 0x9 && c <= 0xD) || c == 0x20 || c == 0x85 ||
    c == 0x200E || c == 0x200F || c == 0x2028 || c == 0x2029;
}

/* The super- and subscript digits (PIP 0112, 4.1): ¹ ² ³ ⁰ ⁴..⁹ ₀..₉ */
static int is_supsub_digit(int c) {
  return c == 0xB2 || c == 0xB3 || c == 0xB9 || c == 0x2070 ||
    (c >= 0x2074 && c <= 0x2079) || (c >= 0x2080 && c <= 0x2089);
}

int classify_unicode() {
  int i;
  char *cp;

  for (i=0; i<MAX_CODE_POINT; i++) {
    if (i == 0x85 || i == 0x2028 || i == 0x2029) { // NEL, LS, PS
      rune_class[i]=RUNETY_EOL;
    } else if (is_pattern_white_space(i)) { // layout (PIP 0112, 4.4)
      rune_class[i]=RUNETY_LAYOUT;
    } else if (has_tbl_prop(i, UCAT_XID_Start)) { // XID_Start
      if (get_tbl_cat(i) == UCAT_Lu) {
        rune_class[i]=RUNETY_UPPERCASE;
      } else {
        rune_class[i]=RUNETY_LOWERCASE;
      }
      // check that XID_Start is included in XID_Continue
      if (!has_tbl_prop(i, UCAT_XID_Continue)) {
        fprintf(stderr, "error: 0x%x is XID_Start but not XID_Continue\n", i);
        return 0;
      }
    } else if (has_tbl_prop(i, UCAT_XID_Continue)) { // XID_Continue
      if (get_tbl_cat(i) == UCAT_Mn_or_Mc || i == 0x200C || i == 0x200D) {
        // combining marks, ZWNJ, ZWJ: continue a name, never start a
        // token (PIP 0112, 4.4.2)
        rune_class[i]=RUNETY_MARK;
      } else {
        rune_class[i]=RUNETY_IDCONT;
      }
    } else if (get_tbl_cat(i) == UCAT_No) { // or 'No'
      // only the super/subscript digits continue a name (PIP 0112, 4.1)
      rune_class[i]=is_supsub_digit(i) ? RUNETY_IDCONT : RUNETY_INVALID;
    } else if (get_tbl_cat(i) == UCAT_Ps) {
      rune_class[i]=RUNETY_OPEN;
    } else if (get_tbl_cat(i) == UCAT_Pe) {
      rune_class[i]=RUNETY_CLOSE;
    } else if (get_tbl_cat(i) == UCAT_Sx_or_Px) { // S* or P*
      rune_class[i]=RUNETY_SOLO;
    } else {
      rune_class[i]=RUNETY_INVALID; // None
    }
  }

#if 0 // Show all codes
  for (i=0; i<MAX_CODE_POINT; i++) {
    printf("0x%x:%d\n", i, rune_class[i]);
  }
#endif

  /* Compute max code (last one that is RUNETY_INVALID) */
  for (i=MAX_CODE_POINT-1; i>=0; i--) {
    if (rune_class[i] != RUNETY_INVALID) break;
  }
  max_rune = i+1;

  /* Table for ASCII */
  for (i=0; i<128; i++) rune_lowtbl[i] = RUNETY_INVALID; /* default (controls) */
  for (i=0; i<128; i++) if (is_pattern_white_space(i)) rune_lowtbl[i] = RUNETY_LAYOUT;
  for (cp="abcdefghijklmnopqrstuvwxyz"; (i = *cp++); )
    rune_lowtbl[i]=RUNETY_LOWERCASE;
  for (cp="ABCDEFGHIJKLMNOPQRSTUVWXYZ_"; (i = *cp++); )
    rune_lowtbl[i]=RUNETY_UPPERCASE;
  for (cp="0123456789"; (i = *cp++); )
    rune_lowtbl[i]=RUNETY_DIGIT;
  for (cp="#$&*+-./:<=>?@^\\`~"; (i = *cp++); )
    rune_lowtbl[i]=RUNETY_SYMBOL;
  for (cp="!;\"'%(),[]{|}"; (i = *cp++); )
    rune_lowtbl[i]=RUNETY_PUNCT;

  return 1;
}

/* (For testing; not get_rune_class, which rune.h defines) */
int gen_rune_class(int c) {
  if (c >= MAX_CODE_POINT) return RUNETY_INVALID;
  return rune_class[c];
}

/* --------------------------------------------------------------------------- */
/* Tables */

/* Four-level table: the class of rune C is

     tbl4[tbl3[tbl2[tbl1[C/ROW]*(ROW/MID) + C%ROW/MID]*(MID/BLK)
               + C%MID/BLK]*BLK + C%BLK]

   (tbl4 holds CLBITS-bit classes).  Each level stores equal groups
   once: blocks of BLK classes, groups of MID/BLK block numbers, rows of
   ROW/MID group numbers.  BLK < MID < ROW are the powers of two that
   give the smallest tables. */

#define CLBITS 4 /* Bits per code class */
#define LEVELS 4

typedef struct {
  int *a; int n; /* entries */
} array_t;

int tbl_blk, tbl_mid, tbl_row; /* BLK, MID, ROW */
int tbl_max; /* max_rune rounded up to ROW */
array_t tbl[LEVELS]; /* tbl[0] is tbl1, ..., tbl[3] is tbl4 */
int tbl_groups[LEVELS]; /* groups in tbl[k] (tbl[0]: its entries) */

static void free_tables(void) {
  int k;
  for (k = 0; k < LEVELS; k++) { free(tbl[k].a); tbl[k].a = NULL; tbl[k].n = 0; }
}

/* Store the N/G groups of G entries of IN once, in OUT; IDS gets the
   number of each group in OUT.  Returns the number of distinct groups
   (-1 if out of memory). */
static int dedupe(const int *in, int n, int g, array_t *out, int *ids) {
  int ng = n / g;
  int hsize = 1, i, groups = 0;
  int *h;
  while (hsize < 2*ng) hsize *= 2;
  h = malloc(hsize * sizeof(int));
  out->a = malloc(n * sizeof(int));
  if (h == NULL || out->a == NULL) { free(h); return -1; }
  for (i = 0; i < hsize; i++) h[i] = -1;
  for (i = 0; i < ng; i++) {
    const int *x = &in[i*g];
    uint32_t hv = 2166136261u;
    int j;
    for (j = 0; j < g; j++) hv = (hv ^ (uint32_t)x[j]) * 16777619u;
    for (j = hv & (hsize-1); h[j] != -1; j = (j+1) & (hsize-1)) {
      if (memcmp(&out->a[h[j]*g], x, g*sizeof(int)) == 0) break;
    }
    if (h[j] == -1) {
      memcpy(&out->a[groups*g], x, g*sizeof(int));
      h[j] = groups++;
    }
    ids[i] = h[j];
  }
  free(h);
  out->n = groups * g;
  return groups;
}

/* Bytes of an entry that holds numbers below N (0 if more than 2) */
static int elem_size(int n) {
  return n <= 256 ? 1 : n <= 65536 ? 2 : 0;
}

/* Size of the tables, 0 if an entry does not fit in 2 bytes */
static int tbl_size(void) {
  int k, size = tbl[LEVELS-1].n * CLBITS / 8;
  for (k = 0; k < LEVELS-1; k++) {
    int w = elem_size(tbl_groups[k+1]);
    if (w == 0) return 0;
    size += tbl[k].n * w;
  }
  return size;
}

/* Fill the tables for BLK, MID and ROW (0 if they do not fit) */
static int gen_tables_for(int blk, int mid, int row) {
  int size[LEVELS] = { 0, row/mid, mid/blk, blk }; /* group sizes */
  int *cur, *ids;
  int n, k;
  free_tables();
  tbl_blk = blk; tbl_mid = mid; tbl_row = row;
  tbl_max = (max_rune + row - 1) / row * row;
  if (tbl_max > MAX_CODE_POINT) return 0;
  /* the classes, then the numbers of the groups of each level */
  n = tbl_max;
  cur = malloc(n * sizeof(int));
  if (cur == NULL) return 0;
  for (k = 0; k < n; k++) cur[k] = rune_class[k];
  for (k = LEVELS-1; k > 0; k--) {
    ids = malloc(n / size[k] * sizeof(int));
    if (ids == NULL) { free(cur); return 0; }
    tbl_groups[k] = dedupe(cur, n, size[k], &tbl[k], ids);
    free(cur);
    if (tbl_groups[k] < 0) { free(ids); return 0; }
    cur = ids;
    n = n / size[k];
  }
  tbl[0].a = cur; tbl[0].n = n; tbl_groups[0] = n;
  return tbl_size() != 0;
}

int gen_tables(void) {
  int c, blk, mid, row;
  int best_blk = 0, best_mid = 0, best_row = 0, best_size = 0;
  for (c = 0; c < max_rune; c++) {
    if (rune_class[c] < 0 || rune_class[c] >= (1<<CLBITS)) {
      printf("aborted: class %d of 0x%x does not fit in %d bits\n",
             rune_class[c], c, CLBITS);
      return 0;
    }
  }
  /* every power of two (a block has at least two entries, which share
     a byte in tbl4) */
  for (blk = 2; blk <= MAX_CODE_POINT; blk *= 2) {
    for (mid = 2*blk; mid <= MAX_CODE_POINT; mid *= 2) {
      for (row = 2*mid; row <= MAX_CODE_POINT; row *= 2) {
        if (!gen_tables_for(blk, mid, row)) continue;
        if (best_size == 0 || tbl_size() < best_size) {
          best_blk = blk; best_mid = mid; best_row = row;
          best_size = tbl_size();
        }
      }
    }
  }
  if (best_size == 0) {
    printf("aborted: no table fits\n");
    return 0;
  }
  return gen_tables_for(best_blk, best_mid, best_row);
}

static const char *elem_type(int n) {
  return elem_size(n) == 1 ? "uint8_t" : "uint16_t";
}

static void print_array(FILE *f, const char *type, const char *name, int *a, int n) {
  int i;
  fprintf(f, "static const %s %s[%d]={\n  ", type, name, n);
  for (i=0; i<n; i++) {
    if (i!=0 && (i&15)==0) fprintf(f, "\n  ");
    fprintf(f, "%d", a[i]);
    if (i!=(n-1)) fprintf(f, ",");
  }
  fprintf(f, "\n};\n");
}

int print_tables(char *file, char *version) {
  int i;

  FILE *f = fopen(file, "w");
  if (f == NULL) return 0;
  printf("Writing table to %s\n", file);

  fprintf(f, "/* Automatically generated from unicode_gen.pl */\n");
  fprintf(f, "\n");
  fprintf(f, "#define UNICODE_VERSION \"%s\"\n", version);
  fprintf(f, "\n");
  fprintf(f, "#define CLBITS %d\n", (int)CLBITS);
  fprintf(f, "#define TBL_ROW %d\n", tbl_row);
  fprintf(f, "#define TBL_MID %d\n", tbl_mid);
  fprintf(f, "#define TBL_BLK %d\n", tbl_blk);
  fprintf(f, "#define MAX_RUNE 0x%x\n", tbl_max);
  fprintf(f, "\n");
  fprintf(f, "/* Size of tables %d bytes */\n", tbl_size());

  print_array(f, elem_type(tbl_groups[1]), "tbl1", tbl[0].a, tbl[0].n);
  print_array(f, elem_type(tbl_groups[2]), "tbl2", tbl[1].a, tbl[1].n);
  print_array(f, elem_type(tbl_groups[3]), "tbl3", tbl[2].a, tbl[2].n);
  /* tbl4, two entries per byte (the first one in the low bits) */
  {
    int n = tbl[3].n/2;
    int *a = malloc(n * sizeof(int));
    if (a == NULL) { fclose(f); return 0; }
    for (i=0; i<n; i++) a[i] = tbl[3].a[2*i] | (tbl[3].a[2*i+1] << CLBITS);
    print_array(f, "uint8_t", "tbl4", a, n);
    free(a);
  }

  /* Bracket pairs */
  fprintf(f, "#define RUNE_PAIRS %d\n", pair_count);
  print_array(f, "uint16_t", "rune_pair_open", pair_open, pair_count);
  print_array(f, "uint16_t", "rune_pair_close", pair_close, pair_count);

  /* Quote pairs */
  fprintf(f, "#define RUNE_QUOTES %d\n", quote_count);
  print_array(f, "uint16_t", "rune_quote_open", quote_open, quote_count);
  print_array(f, "uint16_t", "rune_quote_close", quote_close, quote_count);

  /* Print rune_lowtbl array */
  fprintf(f, "const char rune_lowtbl[128]={\n  ");
  for (i=0; i<128;i++) {
    if (i!=0 && (i&31)==0) fprintf(f, "\n  ");
    fprintf(f, "%d", rune_lowtbl[i]);
    if (i!=(128-1)) fprintf(f, ",");
  }
  if (((i-1)&31)!=0) fprintf(f, "\n");
  fprintf(f, "};\n");

  fclose(f);

  return 1;
}


