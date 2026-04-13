# Nombre_de_fichiers_.fc : 26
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
$(LIB)(axenod.o) \
$(LIB)(axnod1.o) \
$(LIB)(axnod2.o) \
$(LIB)(conecn.o) \
$(LIB)(conova.o) \
$(LIB)(dobela.o) \
$(LIB)(elcntr.o) \
$(LIB)(elmass.o) \
$(LIB)(elraid.o) \
$(LIB)(elsecm.o) \
$(LIB)(encntr.o) \
$(LIB)(enmass.o) \
$(LIB)(enraid.o) \
$(LIB)(ensecm.o) \
$(LIB)(impstr.o) \
$(LIB)(planel.o) \
$(LIB)(preaxe.o) \
$(LIB)(stres1.o) \
$(LIB)(stres2.o) \
$(LIB)(stres3.o) \
$(LIB)(stress.o) \
$(LIB)(traxnd.o) \
$(LIB)(vam3dd.o) \
$(LIB)(vpm2dd.o) \
$(LIB)(vpm2dr.o) \
$(LIB)(vpm3dd.o)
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

