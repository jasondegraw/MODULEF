# Nombre_de_fichiers_.fc : 45
# Valeur_de_MAXSUB  : 330
.SUFFIXES: .a .f .c .o
.c.a:
	@cd $(CompileDir) ; if $(CC) $(CIFLAGS) $(CCFLAGS)   $(sourceDir)/$< >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;        fi
.f.a:
	@cd $(CompileDir) ; if $(F77) $(F77FLAGS) $(sourceDir)/$<  >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;       fi
(%.o):%.c
	@cd $(CompileDir) ; if $(CC) $(CIFLAGS) $(CCFLAGS)   $(sourceDir)/$< >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;        fi
(%.o):%.f
	@cd $(CompileDir) ; if $(F77) $(F77FLAGS) $(sourceDir)/$<  >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;       fi
$(LIB): $(CompileDir) \
$(LIB)(charpl.o) \
$(LIB)(clnoq5.o) \
$(LIB)(cnbsd.o) \
$(LIB)(cnvm23.o) \
$(LIB)(colib0.o) \
$(LIB)(colib2.o) \
$(LIB)(colibh.o) \
$(LIB)(colibp.o) \
$(LIB)(colibr.o) \
$(LIB)(colibt.o) \
$(LIB)(crno5d.o) \
$(LIB)(cvol.o) \
$(LIB)(de3dt2.o) \
$(LIB)(dhext1.o) \
$(LIB)(dtr13d.o) \
$(LIB)(dtri3d.o) \
$(LIB)(elarcm.o) \
$(LIB)(f2d3in.o) \
$(LIB)(gel3d1.o) \
$(LIB)(genop1.o) \
$(LIB)(geotet.o) \
$(LIB)(gntet1.o) \
$(LIB)(grphf4.o) \
$(LIB)(iare.o) \
$(LIB)(indx.o) \
$(LIB)(indz.o) \
$(LIB)(inje.o) \
$(LIB)(itvr.o) \
$(LIB)(ma23el.o) \
$(LIB)(ma23fo.o) \
$(LIB)(ma23ma.o) \
$(LIB)(ma23qu.o) \
$(LIB)(ma23rf.o) \
$(LIB)(ma23se.o) \
$(LIB)(ma2d3d.o) \
$(LIB)(ma2d3e.o) \
$(LIB)(ma2din.o) \
$(LIB)(mc2d3d.o) \
$(LIB)(newelt.o) \
$(LIB)(tn2d3d.o) \
$(LIB)(trixyz.o) \
$(LIB)(verf.o) \
$(LIB)(xyz232.o) \
$(LIB)(xyz233.o) \
$(LIB)(zopol.o)
	cd $(CompileDir);$(AR) $(ARFLAGS) $@ *.o
	rm -r -f  $(CompileDir)
	if [ -n "$(RANLIB)" ] ;  then cd /tmp ; $(RANLIB) $@; fi; exit 0
	@echo $@ is up to date

$(CompileDir): FORCE
	@if [ -d $@ ] ; then  cd $@;$(AR) $(ARFLAGS) $(LIB) *.o;rm -f  *;\
        else mkdir $@;fi; \
        cd $@ ; ln -s $(MR)/ascii/$(MV)/s/include/[a-f]* . ;\
        ln -s $(MR)/ascii/$(MV)/s/include/[g-m]* . ;\
        ln -s $(MR)/ascii/$(MV)/s/include/[n-s]* . ;\
        ln -s $(MR)/ascii/$(MV)/s/include/[t-z]* . ;\
        exit 0

FORCE:

.o.a:;

