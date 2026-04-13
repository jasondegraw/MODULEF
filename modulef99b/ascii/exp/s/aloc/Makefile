# Nombre_de_fichiers_.fc : 17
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
.c.o:
	@cd $(CompileDir) ; if $(CC) $(CIFLAGS) $(CCFLAGS)   $(sourceDir)/$< >>$(output) 2>>$(outpu
t) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;        fi
.f.o:
	@cd $(CompileDir) ; if $(F77) $(F77FLAGS) $(sourceDir)/$<  >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;       fi
$(LIB): $(CompileDir) \
$(LIB)(aldy2p.o) \
$(LIB)(aldya2.o) \
$(LIB)(aldyaj.o) \
$(LIB)(aldyal.o) \
$(LIB)(aldyalc.o) \
$(LIB)(aldyd2.o) \
$(LIB)(aldydl.o) \
$(LIB)(aldyim.o) \
$(LIB)(aldyimc.o) \
$(LIB)(aldyin.o) \
$(LIB)(aldylg.o) \
$(LIB)(aldymx.o) \
$(LIB)(aldynn.o) \
$(LIB)(aldyp2.o) \
$(LIB)(aldyrf.o) \
$(LIB)(aldysz.o) \
$(LIB)(aldyvf.o)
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

