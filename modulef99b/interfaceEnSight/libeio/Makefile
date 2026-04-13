#
# Configure for your system
#

# SGI IRIX
CC = cc
CFLAGS = -O3

# HPUX
#CC = c89
#CFLAGS = -g -D_INCLUDE_HPUX_SOURCE

# Sun Solaris
#CC = cc
#CFLAGS = -g

# END CONFIG

CFILES = in.c out.c results.c
HFILES = eio.h
OFILES = in.o out.o results.o

ALLSOURCE = $(CFILES) $(HFILES)

libeio.a: $(OFILES)
	ar rc $@ $(OFILES)

test: test.o libeio.a
	$(CC) $(CFLAGS) -o test test.o libeio.a

lint:
	lint $(CFILES) > lint.out

clean:
	rm -f libeio.a dependfile core *.o *~ #* *.bak
	@ touch dependfile			

depend:
	@ echo making dependencies...
	@ cc -M $(CFLAGS) $(CFILES) > dependfile

include dependfile
