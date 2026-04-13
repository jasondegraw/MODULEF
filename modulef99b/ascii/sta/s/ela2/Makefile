# Nombre_de_fichiers_.fc : 145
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
$(LIB)(cahp12.o) \
$(LIB)(calin1.o) \
$(LIB)(e1ap1d.o) \
$(LIB)(e1aq1c.o) \
$(LIB)(e2ap2c.o) \
$(LIB)(e2aq2c.o) \
$(LIB)(e2cntr.o) \
$(LIB)(e2mass.o) \
$(LIB)(e2raid.o) \
$(LIB)(e2secm.o) \
$(LIB)(e72axy.o) \
$(LIB)(e72ela.o) \
$(LIB)(eacntr.o) \
$(LIB)(eamass.o) \
$(LIB)(earaid.o) \
$(LIB)(easecm.o) \
$(LIB)(ec2bar.o) \
$(LIB)(ec2n2d.o) \
$(LIB)(ec2nod.o) \
$(LIB)(ec2p1d.o) \
$(LIB)(ec2p1v.o) \
$(LIB)(ec2p2c.o) \
$(LIB)(ec2p2d.o) \
$(LIB)(ec2p2x.o) \
$(LIB)(ec2p3d.o) \
$(LIB)(ec2q1d.o) \
$(LIB)(ec2q2c.o) \
$(LIB)(ec2q2x.o) \
$(LIB)(ec4nod.o) \
$(LIB)(ec5noe.o) \
$(LIB)(ecap1d.o) \
$(LIB)(ecap1x.o) \
$(LIB)(ecap2c.o) \
$(LIB)(ecap2x.o) \
$(LIB)(ecaq1c.o) \
$(LIB)(ecaq1x.o) \
$(LIB)(ecaq2c.o) \
$(LIB)(ecaq2x.o) \
$(LIB)(echp12.o) \
$(LIB)(ecp2p1.o) \
$(LIB)(ed2bar.o) \
$(LIB)(ed2nod.o) \
$(LIB)(ed2p1d.o) \
$(LIB)(ed2p1v.o) \
$(LIB)(ed2p2c.o) \
$(LIB)(ed2p2d.o) \
$(LIB)(ed2p3d.o) \
$(LIB)(ed2por.o) \
$(LIB)(ed2q1d.o) \
$(LIB)(ed2q2c.o) \
$(LIB)(ed2q2d.o) \
$(LIB)(ed2rac.o) \
$(LIB)(ed4nod.o) \
$(LIB)(ed5noe.o) \
$(LIB)(edap1d.o) \
$(LIB)(edap2c.o) \
$(LIB)(edaq1c.o) \
$(LIB)(edaq2c.o) \
$(LIB)(edhp12.o) \
$(LIB)(edp2p1.o) \
$(LIB)(em2bar.o) \
$(LIB)(em2n2d.o) \
$(LIB)(em2p1d.o) \
$(LIB)(em2p1v.o) \
$(LIB)(em2p2c.o) \
$(LIB)(em2p2d.o) \
$(LIB)(em2p2x.o) \
$(LIB)(em2p3d.o) \
$(LIB)(em2por.o) \
$(LIB)(em2q1d.o) \
$(LIB)(em2q2c.o) \
$(LIB)(em2q2x.o) \
$(LIB)(em2rac.o) \
$(LIB)(em5noe.o) \
$(LIB)(emap1d.o) \
$(LIB)(emap1x.o) \
$(LIB)(emap2c.o) \
$(LIB)(emap2x.o) \
$(LIB)(emaq1c.o) \
$(LIB)(emaq1x.o) \
$(LIB)(emaq2c.o) \
$(LIB)(emaq2x.o) \
$(LIB)(emp2p1.o) \
$(LIB)(en2ela.o) \
$(LIB)(er2bar.o) \
$(LIB)(er2n2d.o) \
$(LIB)(er2nod.o) \
$(LIB)(er2p1d.o) \
$(LIB)(er2p1v.o) \
$(LIB)(er2p2c.o) \
$(LIB)(er2p2d.o) \
$(LIB)(er2p2x.o) \
$(LIB)(er2p3d.o) \
$(LIB)(er2por.o) \
$(LIB)(er2q1d.o) \
$(LIB)(er2q2c.o) \
$(LIB)(er2q2x.o) \
$(LIB)(er2rac.o) \
$(LIB)(er4nod.o) \
$(LIB)(er5noe.o) \
$(LIB)(erap1d.o) \
$(LIB)(erap1x.o) \
$(LIB)(erap2c.o) \
$(LIB)(erap2x.o) \
$(LIB)(eraq1c.o) \
$(LIB)(eraq1x.o) \
$(LIB)(eraq2c.o) \
$(LIB)(eraq2x.o) \
$(LIB)(erhp12.o) \
$(LIB)(erp2p1.o) \
$(LIB)(es2bar.o) \
$(LIB)(es2n2d.o) \
$(LIB)(es2nod.o) \
$(LIB)(es2p1d.o) \
$(LIB)(es2p1v.o) \
$(LIB)(es2p2c.o) \
$(LIB)(es2p2d.o) \
$(LIB)(es2p2x.o) \
$(LIB)(es2p3d.o) \
$(LIB)(es2por.o) \
$(LIB)(es2q1d.o) \
$(LIB)(es2q2c.o) \
$(LIB)(es2q2x.o) \
$(LIB)(es2rac.o) \
$(LIB)(es4nod.o) \
$(LIB)(es5noe.o) \
$(LIB)(esap1d.o) \
$(LIB)(esap1x.o) \
$(LIB)(esap2c.o) \
$(LIB)(esap2x.o) \
$(LIB)(esaq1c.o) \
$(LIB)(esaq1x.o) \
$(LIB)(esaq2c.o) \
$(LIB)(esaq2x.o) \
$(LIB)(eshp12.o) \
$(LIB)(esp2p1.o) \
$(LIB)(inise2.o) \
$(LIB)(inise3.o) \
$(LIB)(init.o) \
$(LIB)(initp.o) \
$(LIB)(initr.o) \
$(LIB)(initv.o) \
$(LIB)(mupli1.o) \
$(LIB)(rehp12.o) \
$(LIB)(v72ela.o)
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

