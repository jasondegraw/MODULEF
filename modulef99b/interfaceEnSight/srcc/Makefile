#
# Configure for your system
#
DIRLIB = ../libeio

# SGI IRIX
LD = f77
FF = f77
CC = cc
#CFLAGS = -O -DF77_NO_UNDERSCORE
CFLAGS = -O
FFLAGS = -O
LFLAGS = -O

# HPUX
#CC = c89

# END CONFIG

CFILES = hcode.c element.c m_ddl.c m_variable.c m_b.c m_nopo.c m_geom.c tr_b_variable.c tr_nopo_geom.c p_interf.c InitData.c in.c out.c results.c
HFILES = hcode.h element.h m_variable.h m_b.h m_nopo.h m_geom.h tr_nopo_geom.h tr_b_variable.h m_ddl.h eio.h underscore.h
FFILES = lire_b.f lire_nopo.f
OFILES = p_interf.o hcode.o element.o m_ddl.o m_variable.o lire_b.o m_b.o lire_nopo.o m_nopo.o m_geom.o tr_b_variable.o tr_nopo_geom.o InitData.o in.o out.o results.o

ALLSOURCE = $(CFILES) $(HFILES) $(FFILES)

%.o:%.f
	$(F77) $(FFLAGS) -c $<

interfxx: $(OFILES)
	$(LD) $(LFLAGS) $(OFILES) -o $@
clean:
	rm -f *~ *.o interfxx
