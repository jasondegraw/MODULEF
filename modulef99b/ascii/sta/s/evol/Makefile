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
$(LIB)(evceas.o) \
$(LIB)(evclma.o) \
$(LIB)(evgder.o) \
$(LIB)(evimpr.o) \
$(LIB)(evlimi.o) \
$(LIB)(evmeth.o) \
$(LIB)(evmul1.o) \
$(LIB)(evmul2.o) \
$(LIB)(evof2p.o) \
$(LIB)(evofge.o) \
$(LIB)(evofmp.o) \
$(LIB)(evofrk.o) \
$(LIB)(evolg1.o) \
$(LIB)(evolge.o) \
$(LIB)(evolm1.o) \
$(LIB)(evolmp.o) \
$(LIB)(evolr1.o) \
$(LIB)(evolrk.o) \
$(LIB)(evom1.o) \
$(LIB)(evsauv.o) \
$(LIB)(inte1q.o) \
$(LIB)(interq.o) \
$(LIB)(mode1.o) \
$(LIB)(mode11.o) \
$(LIB)(mode2.o) \
$(LIB)(mode22.o) \
$(LIB)(mode3.o) \
$(LIB)(mode33.o) \
$(LIB)(mode4.o) \
$(LIB)(mode44.o) \
$(LIB)(mode5.o) \
$(LIB)(mode55.o) \
$(LIB)(mode6.o) \
$(LIB)(mode66.o) \
$(LIB)(mode7.o) \
$(LIB)(mode77.o) \
$(LIB)(mode8.o) \
$(LIB)(mode88.o) \
$(LIB)(mode9.o) \
$(LIB)(mode99.o) \
$(LIB)(mumv.o) \
$(LIB)(transi.o)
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

