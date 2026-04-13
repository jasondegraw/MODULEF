# Nombre_de_fichiers_.fc : 112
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
$(LIB)(adbloc.o) \
$(LIB)(cahp45.o) \
$(LIB)(cal3d.o) \
$(LIB)(e13q1d.o) \
$(LIB)(e13sur.o) \
$(LIB)(e23del.o) \
$(LIB)(e33inv.o) \
$(LIB)(e3cntr.o) \
$(LIB)(e3mass.o) \
$(LIB)(e3raid.o) \
$(LIB)(e3secm.o) \
$(LIB)(e43ded.o) \
$(LIB)(e53dee.o) \
$(LIB)(e63ede.o) \
$(LIB)(e73ela.o) \
$(LIB)(ec3bar.o) \
$(LIB)(ec3c2y.o) \
$(LIB)(ec3p1d.o) \
$(LIB)(ec3p1v.o) \
$(LIB)(ec3por.o) \
$(LIB)(ec3q1d.o) \
$(LIB)(ec3q2c.o) \
$(LIB)(ec3q2d.o) \
$(LIB)(ec3q2x.o) \
$(LIB)(ec3r1d.o) \
$(LIB)(echp45.o) \
$(LIB)(ecnq2c.o) \
$(LIB)(ecnq2d.o) \
$(LIB)(ed3bar.o) \
$(LIB)(ed3p1d.o) \
$(LIB)(ed3p1v.o) \
$(LIB)(ed3p2c.o) \
$(LIB)(ed3p2d.o) \
$(LIB)(ed3por.o) \
$(LIB)(ed3q1d.o) \
$(LIB)(ed3q2c.o) \
$(LIB)(ed3q2d.o) \
$(LIB)(ed3r1d.o) \
$(LIB)(ed3r2c.o) \
$(LIB)(ed3r2d.o) \
$(LIB)(edhp45.o) \
$(LIB)(edip1d.o) \
$(LIB)(edir1d.o) \
$(LIB)(em3bar.o) \
$(LIB)(em3p1d.o) \
$(LIB)(em3p1v.o) \
$(LIB)(em3p2c.o) \
$(LIB)(em3p2d.o) \
$(LIB)(em3por.o) \
$(LIB)(em3q1d.o) \
$(LIB)(em3q1x.o) \
$(LIB)(em3q2c.o) \
$(LIB)(em3q2d.o) \
$(LIB)(em3q2x.o) \
$(LIB)(em3r1d.o) \
$(LIB)(em3r2c.o) \
$(LIB)(em3r2d.o) \
$(LIB)(emnc2x.o) \
$(LIB)(emnq2c.o) \
$(LIB)(emnq2d.o) \
$(LIB)(er3bar.o) \
$(LIB)(er3c2x.o) \
$(LIB)(er3c2y.o) \
$(LIB)(er3p1d.o) \
$(LIB)(er3p1v.o) \
$(LIB)(er3p2c.o) \
$(LIB)(er3p2d.o) \
$(LIB)(er3por.o) \
$(LIB)(er3q1d.o) \
$(LIB)(er3q1x.o) \
$(LIB)(er3q2c.o) \
$(LIB)(er3q2d.o) \
$(LIB)(er3q2x.o) \
$(LIB)(er3r1d.o) \
$(LIB)(er3r2c.o) \
$(LIB)(er3r2d.o) \
$(LIB)(erhp45.o) \
$(LIB)(erip1d.o) \
$(LIB)(erir1d.o) \
$(LIB)(ernq2c.o) \
$(LIB)(ernq2d.o) \
$(LIB)(ernr1d.o) \
$(LIB)(es3bar.o) \
$(LIB)(es3c2x.o) \
$(LIB)(es3p1d.o) \
$(LIB)(es3p1v.o) \
$(LIB)(es3p2c.o) \
$(LIB)(es3p2d.o) \
$(LIB)(es3por.o) \
$(LIB)(es3q1d.o) \
$(LIB)(es3q1x.o) \
$(LIB)(es3q2c.o) \
$(LIB)(es3q2d.o) \
$(LIB)(es3q2x.o) \
$(LIB)(es3r1d.o) \
$(LIB)(es3r2c.o) \
$(LIB)(es3r2d.o) \
$(LIB)(es3r2x.o) \
$(LIB)(eshp45.o) \
$(LIB)(esnq2c.o) \
$(LIB)(esnq2d.o) \
$(LIB)(esnr1d.o) \
$(LIB)(examas.o) \
$(LIB)(fonbas.o) \
$(LIB)(initbb.o) \
$(LIB)(initco.o) \
$(LIB)(inittt.o) \
$(LIB)(mupold.o) \
$(LIB)(rehp45.o) \
$(LIB)(somd.o) \
$(LIB)(th3por.o) \
$(LIB)(v73ela.o)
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

