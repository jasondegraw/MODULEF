# Nombre_de_fichiers_.fc : 42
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
$(LIB)(cata.o) \
$(LIB)(catall.o) \
$(LIB)(catbfe.o) \
$(LIB)(catbfl.o) \
$(LIB)(catchc.o) \
$(LIB)(catcrc.o) \
$(LIB)(catcre.o) \
$(LIB)(catdec.o) \
$(LIB)(caterr.o) \
$(LIB)(catfer.o) \
$(LIB)(catimc.o) \
$(LIB)(catlon.o) \
$(LIB)(catoua.o) \
$(LIB)(catoun.o) \
$(LIB)(catram.o) \
$(LIB)(catrec.o) \
$(LIB)(catvdl.o) \
$(LIB)(catx.o) \
$(LIB)(catxl.o) \
$(LIB)(deciew.o) \
$(LIB)(helpnl.o) \
$(LIB)(probb.o) \
$(LIB)(probba.o) \
$(LIB)(probbc.o) \
$(LIB)(probbm.o) \
$(LIB)(probbp.o) \
$(LIB)(probbt.o) \
$(LIB)(procaw.o) \
$(LIB)(procb.o) \
$(LIB)(procb1.o) \
$(LIB)(profer.o) \
$(LIB)(proima.o) \
$(LIB)(proimn.o) \
$(LIB)(proimt.o) \
$(LIB)(proimw.o) \
$(LIB)(prolc.o) \
$(LIB)(propb.o) \
$(LIB)(propc.o) \
$(LIB)(propc1.o) \
$(LIB)(propc2.o) \
$(LIB)(prorec.o) \
$(LIB)(prores.o)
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

