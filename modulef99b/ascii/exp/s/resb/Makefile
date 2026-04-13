# Nombre_de_fichiers_.fc : 30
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
$(LIB)(bloq1c.o) \
$(LIB)(bloq1d.o) \
$(LIB)(bloq1r.o) \
$(LIB)(caplu2.o) \
$(LIB)(clbd1c.o) \
$(LIB)(clbd1d.o) \
$(LIB)(clbd1r.o) \
$(LIB)(clbrlc.o) \
$(LIB)(clbrld.o) \
$(LIB)(clbrlr.o) \
$(LIB)(climpc.o) \
$(LIB)(cmaxrc.o) \
$(LIB)(cmaxrd.o) \
$(LIB)(cmaxrr.o) \
$(LIB)(ecribc.o) \
$(LIB)(ecribd.o) \
$(LIB)(ecribr.o) \
$(LIB)(indi.o) \
$(LIB)(initm1.o) \
$(LIB)(nuadre.o) \
$(LIB)(rangmn.o) \
$(LIB)(tpap1c.o) \
$(LIB)(tpap1d.o) \
$(LIB)(tpap1r.o) \
$(LIB)(tpap3c.o) \
$(LIB)(tpap3d.o) \
$(LIB)(tpap3r.o) \
$(LIB)(tpbc.o) \
$(LIB)(tpbd.o) \
$(LIB)(tpbr.o)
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

