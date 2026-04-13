# Nombre_de_fichiers_.fc : 194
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
$(LIB)(a2dpr.o) \
$(LIB)(a2nspr.o) \
$(LIB)(a2nssr.o) \
$(LIB)(a2spr.o) \
$(LIB)(acap1r.o) \
$(LIB)(acca1r.o) \
$(LIB)(acca2r.o) \
$(LIB)(ahmnsr.o) \
$(LIB)(ahsnsr.o) \
$(LIB)(ama2br.o) \
$(LIB)(amamsr.o) \
$(LIB)(amat1r.o) \
$(LIB)(amat2r.o) \
$(LIB)(amatbr.o) \
$(LIB)(amnsyr.o) \
$(LIB)(amsymr.o) \
$(LIB)(apbebr.o) \
$(LIB)(apbhmr.o) \
$(LIB)(asdiar.o) \
$(LIB)(asgc1r.o) \
$(LIB)(asnsyr.o) \
$(LIB)(assbpr.o) \
$(LIB)(assebr.o) \
$(LIB)(assmbr.o) \
$(LIB)(assymr.o) \
$(LIB)(astr1r.o) \
$(LIB)(axebdr.o) \
$(LIB)(blgc1r.o) \
$(LIB)(bloatr.o) \
$(LIB)(blomhr.o) \
$(LIB)(blomsr.o) \
$(LIB)(bloqhr.o) \
$(LIB)(borhmr.o) \
$(LIB)(borner.o) \
$(LIB)(calpsr.o) \
$(LIB)(calver.o) \
$(LIB)(capplr.o) \
$(LIB)(cavplr.o) \
$(LIB)(ccamar.o) \
$(LIB)(ccmuar.o) \
$(LIB)(cdiacr.o) \
$(LIB)(cdlu1r.o) \
$(LIB)(cdlu2r.o) \
$(LIB)(chin1r.o) \
$(LIB)(chmc1r.o) \
$(LIB)(chms2r.o) \
$(LIB)(chms3r.o) \
$(LIB)(chol1r.o) \
$(LIB)(clatlr.o) \
$(LIB)(clatrr.o) \
$(LIB)(clgc1r.o) \
$(LIB)(clgc2r.o) \
$(LIB)(clgc3r.o) \
$(LIB)(clhm1r.o) \
$(LIB)(clvvpr.o) \
$(LIB)(coefr.o) \
$(LIB)(conest.o) \
$(LIB)(conlur.o) \
$(LIB)(cpssnr.o) \
$(LIB)(crin1r.o) \
$(LIB)(crmc1r.o) \
$(LIB)(crmc3r.o) \
$(LIB)(croc1r.o) \
$(LIB)(croh1r.o) \
$(LIB)(csamar.o) \
$(LIB)(dcrmsr.o) \
$(LIB)(derehr.o) \
$(LIB)(dermsr.o) \
$(LIB)(detetr.o) \
$(LIB)(dethmr.o) \
$(LIB)(dfr.o) \
$(LIB)(dfsr.o) \
$(LIB)(dgra1r.o) \
$(LIB)(dgra2r.o) \
$(LIB)(dmua1r.o) \
$(LIB)(drch1r.o) \
$(LIB)(drchir.o) \
$(LIB)(drcr1r.o) \
$(LIB)(drcr3r.o) \
$(LIB)(drcrhr.o) \
$(LIB)(drcrir.o) \
$(LIB)(drgmsr.o) \
$(LIB)(drhmgr.o) \
$(LIB)(drms1r.o) \
$(LIB)(drms2r.o) \
$(LIB)(drms3r.o) \
$(LIB)(drms4r.o) \
$(LIB)(ea06cr.o) \
$(LIB)(ea08cr.o) \
$(LIB)(ea09cr.o) \
$(LIB)(eleplr.o) \
$(LIB)(elesnr.o) \
$(LIB)(elisnr.o) \
$(LIB)(epslon.o) \
$(LIB)(fact1r.o) \
$(LIB)(fusior.o) \
$(LIB)(gauhmr.o) \
$(LIB)(gausr.o) \
$(LIB)(gcdiar.o) \
$(LIB)(grammr.o) \
$(LIB)(hym2mr.o) \
$(LIB)(hymbar.o) \
$(LIB)(hymbsr.o) \
$(LIB)(ichr1r.o) \
$(LIB)(ilung.o) \
$(LIB)(impvpr.o) \
$(LIB)(initar.o) \
$(LIB)(initfr.o) \
$(LIB)(initmr.o) \
$(LIB)(inprer.o) \
$(LIB)(intex2.o) \
$(LIB)(intm1r.o) \
$(LIB)(inv1.o) \
$(LIB)(inv1cr.o) \
$(LIB)(inv1gr.o) \
$(LIB)(inv2.o) \
$(LIB)(inv2bs.o) \
$(LIB)(inv2cr.o) \
$(LIB)(inv2gr.o) \
$(LIB)(inv3.o) \
$(LIB)(inv3cr.o) \
$(LIB)(inverr.o) \
$(LIB)(invgar.o) \
$(LIB)(iteinr.o) \
$(LIB)(iter1r.o) \
$(LIB)(iter2r.o) \
$(LIB)(jacobr.o) \
$(LIB)(lancmr.o) \
$(LIB)(lanczr.o) \
$(LIB)(lanpsr.o) \
$(LIB)(limb.o) \
$(LIB)(limir.o) \
$(LIB)(maxb1r.o) \
$(LIB)(maxb2r.o) \
$(LIB)(maxc1r.o) \
$(LIB)(maxc2r.o) \
$(LIB)(maxmcr.o) \
$(LIB)(mc04br.o) \
$(LIB)(mire1r.o) \
$(LIB)(mire2r.o) \
$(LIB)(mua2pr.o) \
$(LIB)(multip.o) \
$(LIB)(mzab1r.o) \
$(LIB)(mzab2r.o) \
$(LIB)(mzms1r.o) \
$(LIB)(mzms2r.o) \
$(LIB)(nvahmr.o) \
$(LIB)(nvalpr.o) \
$(LIB)(omotr.o) \
$(LIB)(ordrer.o) \
$(LIB)(orthmr.o) \
$(LIB)(orthor.o) \
$(LIB)(pcdlir.o) \
$(LIB)(pelcar.o) \
$(LIB)(poincr.o) \
$(LIB)(proplr.o) \
$(LIB)(prosnr.o) \
$(LIB)(proswr.o) \
$(LIB)(prov.o) \
$(LIB)(qrmodr.o) \
$(LIB)(radlir.o) \
$(LIB)(ratqr.o) \
$(LIB)(ravvir.o) \
$(LIB)(rela1r.o) \
$(LIB)(rela2r.o) \
$(LIB)(relab.o) \
$(LIB)(relaxb.o) \
$(LIB)(relevr.o) \
$(LIB)(remonr.o) \
$(LIB)(renfrr.o) \
$(LIB)(reordr.o) \
$(LIB)(reorlr.o) \
$(LIB)(rfr.o) \
$(LIB)(sdb2mr.o) \
$(LIB)(secinr.o) \
$(LIB)(sgausr.o) \
$(LIB)(simgcr.o) \
$(LIB)(sshm1r.o) \
$(LIB)(ssor1r.o) \
$(LIB)(ssor2r.o) \
$(LIB)(sspa1r.o) \
$(LIB)(sspacr.o) \
$(LIB)(ssphmr.o) \
$(LIB)(tapber.o) \
$(LIB)(tpaphr.o) \
$(LIB)(tpatrr.o) \
$(LIB)(trahmr.o) \
$(LIB)(transr.o) \
$(LIB)(trapbr.o) \
$(LIB)(travex.o) \
$(LIB)(travin.o) \
$(LIB)(trensr.o) \
$(LIB)(vecsnr.o) \
$(LIB)(vvpdlr.o)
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

