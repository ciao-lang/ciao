/*
 *  eng_start.h
 *
 *  Load and execute a bytecode executable.
 *
 *  See Copyright Notice in ciaoengine.pl
 */

#ifndef _CIAO_ENG_START_H
#define _CIAO_ENG_START_H

#if !defined(OPTIM_COMP)
extern char **prolog_argv;
extern int prolog_argc;
CVOID__PROTO(load_ql_files, FILE *qfile, intmach_t file_len,
             const unsigned char *mem, size_t mem_len);
void eng_set_boot_bytecode(const unsigned char *bc, size_t len);
void eng_set_engine_dir(const char *dir);
const char *eng_engine_dir(void);
worker_t *create_and_init_wam(void);
void create_source_path(char *pathname);
#endif

void engine_set_opts(const char **optv, int optc, const char **boot_path);
void engine_init(const char *boot_path, const char *emulator);
#if defined(OPTIM_COMP)
CVOID__PROTO(engine_finish);
#endif

int engine_start(int argc, char **argv);
void engine_exit(int exit_code);

#endif /* _CIAO_ENG_START_H */

