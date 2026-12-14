/*
 *  atomic_basic.h
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_ATOMIC_BASIC_H
#define _CIAO_ATOMIC_BASIC_H

CVOID__PROTO(number_to_string, tagged_t term, int base);
CBOOL__PROTO(string_to_number, char *str, int base, bool_t allow_radix, tagged_t *strnum, int liveregs);

intmach_t utf8_rune_count(const char *s, intmach_t n);
CFUN__PROTO(utf8_to_list, tagged_t, const char *s, intmach_t n);
CFUN__PROTO(utf8_to_char_list, tagged_t, const char *s, intmach_t n);
tagged_t rune_char_atom(c_rune_t r);
bool_t atom_char_rune(tagged_t t, c_rune_t *r);

#endif /* _CIAO_ATOMIC_BASIC_H */
