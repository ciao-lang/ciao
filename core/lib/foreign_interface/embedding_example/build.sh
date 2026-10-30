#!/bin/sh

# (compiler, flags and libraries of the Ciao engine, see ciao-config)
CC=$(ciao-config --cc)
LD=$(ciao-config --ld)

# ciaoc -c test.pl
ciaoc -x -o test.cpx -s test.pl
$CC -c $(ciao-config --cflags) test.c
$LD $(ciao-config --ldflags) -o test test.o $(ciao-config --libs)
