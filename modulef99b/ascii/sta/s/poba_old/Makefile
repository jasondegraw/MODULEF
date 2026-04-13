# Nombre_de_fichiers_.fc : 36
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
$(LIB)(cl3q2c.o) \
$(LIB)(cl3r2c.o) \
$(LIB)(derfa1.o) \
$(LIB)(derfac.o) \
$(LIB)(gface.o) \
$(LIB)(impoba.o) \
$(LIB)(impobv.o) \
$(LIB)(imppob.o) \
$(LIB)(imppon.o) \
$(LIB)(poba.o) \
$(LIB)(poban.o) \
$(LIB)(pobav.o) \
$(LIB)(prod.o) \
$(LIB)(supoba.o) \
$(LIB)(supobn.o) \
$(LIB)(ta2p3d.o) \
$(LIB)(ta2q2s.o) \
$(LIB)(ta3coq.o) \
$(LIB)(ta3q2d.o) \
$(LIB)(ta3q2s.o) \
$(LIB)(vad2q5.o) \
$(LIB)(vad3q1.o) \
$(LIB)(vadap1.o) \
$(LIB)(vadap2.o) \
$(LIB)(vadaq1.o) \
$(LIB)(vapor2.o) \
$(LIB)(vapor3.o) \
$(LIB)(var2q4.o) \
$(LIB)(var2q5.o) \
$(LIB)(vdq2r2.o) \
$(LIB)(vdq2r3.o) \
$(LIB)(vpd1.o) \
$(LIB)(vsq1r2.o) \
$(LIB)(vsq1r3.o) \
$(LIB)(vsq2r2.o) \
$(LIB)(vsq2r3.o)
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

