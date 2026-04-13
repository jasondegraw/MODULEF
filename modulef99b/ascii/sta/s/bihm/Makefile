# Nombre_de_fichiers_.fc : 48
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
$(LIB)(bihap1.o) \
$(LIB)(bihap2.o) \
$(LIB)(dbip1d.o) \
$(LIB)(dbip1r.o) \
$(LIB)(dbip2d.o) \
$(LIB)(dbip2r.o) \
$(LIB)(dediri.o) \
$(LIB)(derefr.o) \
$(LIB)(derf1d.o) \
$(LIB)(derf1r.o) \
$(LIB)(facm1d.o) \
$(LIB)(facm1r.o) \
$(LIB)(facmaf.o) \
$(LIB)(gdp1dd.o) \
$(LIB)(gdp1dr.o) \
$(LIB)(gdp2cd.o) \
$(LIB)(gdp2cr.o) \
$(LIB)(gdp2dd.o) \
$(LIB)(gdp2dr.o) \
$(LIB)(gradcd.o) \
$(LIB)(gradco.o) \
$(LIB)(gradcr.o) \
$(LIB)(mdp1dd.o) \
$(LIB)(mdp1dr.o) \
$(LIB)(mdp2cd.o) \
$(LIB)(mdp2cr.o) \
$(LIB)(mdp2dd.o) \
$(LIB)(mdp2dr.o) \
$(LIB)(prco1d.o) \
$(LIB)(prco1r.o) \
$(LIB)(prcol.o) \
$(LIB)(psvd.o) \
$(LIB)(psvr.o) \
$(LIB)(rdp1dd.o) \
$(LIB)(rdp1dr.o) \
$(LIB)(rdp2cd.o) \
$(LIB)(rdp2cr.o) \
$(LIB)(rdp2dd.o) \
$(LIB)(rdp2dr.o) \
$(LIB)(sdp1dd.o) \
$(LIB)(sdp1dr.o) \
$(LIB)(sdp2cd.o) \
$(LIB)(sdp2cr.o) \
$(LIB)(sdp2dd.o) \
$(LIB)(sdp2dr.o) \
$(LIB)(sem.o) \
$(LIB)(sem1d.o) \
$(LIB)(sem1r.o)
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

