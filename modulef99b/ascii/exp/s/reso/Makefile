# Nombre_de_fichiers_.fc : 114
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
$(LIB)(accmca.o) \
$(LIB)(adi.o) \
$(LIB)(adiblk.o) \
$(LIB)(adifct.o) \
$(LIB)(adimfe.o) \
$(LIB)(adintl.o) \
$(LIB)(adrhm1.o) \
$(LIB)(adrhm2.o) \
$(LIB)(amat2.o) \
$(LIB)(amatb.o) \
$(LIB)(amathm.o) \
$(LIB)(amatms.o) \
$(LIB)(asembv.o) \
$(LIB)(asmagc.o) \
$(LIB)(asmapc.o) \
$(LIB)(asmaps.o) \
$(LIB)(asmbmc.o) \
$(LIB)(asmbms.o) \
$(LIB)(assama.o) \
$(LIB)(assatr.o) \
$(LIB)(assebc.o) \
$(LIB)(assmua.o) \
$(LIB)(calplu.o) \
$(LIB)(calpn1.o) \
$(LIB)(calpn2.o) \
$(LIB)(calpn3.o) \
$(LIB)(calpn4.o) \
$(LIB)(calpnt.o) \
$(LIB)(caplu1.o) \
$(LIB)(ccamat.o) \
$(LIB)(ccmua.o) \
$(LIB)(cholhm.o) \
$(LIB)(cholms.o) \
$(LIB)(cholpc.o) \
$(LIB)(cholps.o) \
$(LIB)(clatri.o) \
$(LIB)(clbdls.o) \
$(LIB)(clchhm.o) \
$(LIB)(climgc.o) \
$(LIB)(climii.o) \
$(LIB)(climit.o) \
$(LIB)(climjt.o) \
$(LIB)(climps.o) \
$(LIB)(cmua.o) \
$(LIB)(compbr.o) \
$(LIB)(compl.o) \
$(LIB)(comprx.o) \
$(LIB)(condlu.o) \
$(LIB)(crouhm.o) \
$(LIB)(croupc.o) \
$(LIB)(csamat.o) \
$(LIB)(derehm.o) \
$(LIB)(determ.o) \
$(LIB)(dgrada.o) \
$(LIB)(dlbloq.o) \
$(LIB)(dmuam.o) \
$(LIB)(drchms.o) \
$(LIB)(drchpc.o) \
$(LIB)(drchps.o) \
$(LIB)(drcrhm.o) \
$(LIB)(drcrpc.o) \
$(LIB)(drdims.o) \
$(LIB)(drgahm.o) \
$(LIB)(drgapc.o) \
$(LIB)(evprof.o) \
$(LIB)(factos.o) \
$(LIB)(faingc.o) \
$(LIB)(fanigc.o) \
$(LIB)(front.o) \
$(LIB)(gaushm.o) \
$(LIB)(gauspc.o) \
$(LIB)(gcdiag.o) \
$(LIB)(hym2ms.o) \
$(LIB)(hymapb.o) \
$(LIB)(ichrgc.o) \
$(LIB)(inil.o) \
$(LIB)(iteinv.o) \
$(LIB)(lancmf.o) \
$(LIB)(lanczo.o) \
$(LIB)(lanpst.o) \
$(LIB)(mua2pc.o) \
$(LIB)(muabpc.o) \
$(LIB)(obst.o) \
$(LIB)(pfron.o) \
$(LIB)(precom.o) \
$(LIB)(precro.o) \
$(LIB)(prepa1.o) \
$(LIB)(prepac.o) \
$(LIB)(prepaf.o) \
$(LIB)(prepg1.o) \
$(LIB)(prepg2.o) \
$(LIB)(prepgc.o) \
$(LIB)(preph1.o) \
$(LIB)(prephm.o) \
$(LIB)(preprl.o) \
$(LIB)(preprm.o) \
$(LIB)(profm1.o) \
$(LIB)(profm2.o) \
$(LIB)(qrmodu.o) \
$(LIB)(redlib.o) \
$(LIB)(relax.o) \
$(LIB)(relaxa.o) \
$(LIB)(sdb2mc.o) \
$(LIB)(sdb2ms.o) \
$(LIB)(secinv.o) \
$(LIB)(simpgc.o) \
$(LIB)(sol.o) \
$(LIB)(somts.o) \
$(LIB)(ssorgc.o) \
$(LIB)(sspace.o) \
$(LIB)(sspahm.o) \
$(LIB)(sweepx.o) \
$(LIB)(sweepy.o) \
$(LIB)(tpfr.o)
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

