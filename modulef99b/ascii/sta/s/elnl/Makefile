# Nombre_de_fichiers_.fc : 69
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
$(LIB)(actuab.o) \
$(LIB)(c2pm.o) \
$(LIB)(calcu.o) \
$(LIB)(calstp.o) \
$(LIB)(clasvp.o) \
$(LIB)(climel.o) \
$(LIB)(cofbi.o) \
$(LIB)(comat4.o) \
$(LIB)(comat6.o) \
$(LIB)(contrc.o) \
$(LIB)(convoi.o) \
$(LIB)(cotae.o) \
$(LIB)(cp2m.o) \
$(LIB)(crout9.o) \
$(LIB)(ct2p1d.o) \
$(LIB)(ct2q1d.o) \
$(LIB)(desrem.o) \
$(LIB)(det3.o) \
$(LIB)(dirica.o) \
$(LIB)(dogda9.o) \
$(LIB)(dogdn2.o) \
$(LIB)(dogdn3.o) \
$(LIB)(dogdnp.o) \
$(LIB)(elapl1.o) \
$(LIB)(elapl2.o) \
$(LIB)(elapl3.o) \
$(LIB)(elapl4.o) \
$(LIB)(elapla.o) \
$(LIB)(evaluj.o) \
$(LIB)(fani.o) \
$(LIB)(flubin.o) \
$(LIB)(gdefin.o) \
$(LIB)(grab4.o) \
$(LIB)(grab7.o) \
$(LIB)(grab7p.o) \
$(LIB)(grab8.o) \
$(LIB)(grad.o) \
$(LIB)(invr32.o) \
$(LIB)(multi.o) \
$(LIB)(newt3.o) \
$(LIB)(newt9.o) \
$(LIB)(poste1.o) \
$(LIB)(postel.o) \
$(LIB)(prdp2.o) \
$(LIB)(prela3.o) \
$(LIB)(presio.o) \
$(LIB)(pressu.o) \
$(LIB)(prvm2.o) \
$(LIB)(resolu.o) \
$(LIB)(seco7p.o) \
$(LIB)(secon4.o) \
$(LIB)(secon7.o) \
$(LIB)(secon8.o) \
$(LIB)(sigel1.o) \
$(LIB)(sigel2.o) \
$(LIB)(sigel3.o) \
$(LIB)(sigel4.o) \
$(LIB)(sigel5.o) \
$(LIB)(sigel6.o) \
$(LIB)(sigela.o) \
$(LIB)(torbi2.o) \
$(LIB)(torbi3.o) \
$(LIB)(torbi4.o) \
$(LIB)(torbin.o) \
$(LIB)(torsel.o) \
$(LIB)(tridia.o) \
$(LIB)(vp2tri.o) \
$(LIB)(vp3tri.o) \
$(LIB)(vpm3d.o)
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

