# Nombre_de_fichiers_.fc : 193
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
$(LIB)(a2dpd.o) \
$(LIB)(a2nspd.o) \
$(LIB)(a2nssd.o) \
$(LIB)(a2spd.o) \
$(LIB)(acap1d.o) \
$(LIB)(acca1d.o) \
$(LIB)(acca2d.o) \
$(LIB)(ahmnsd.o) \
$(LIB)(ahsnsd.o) \
$(LIB)(ama2bd.o) \
$(LIB)(amamsd.o) \
$(LIB)(amat1d.o) \
$(LIB)(amat2d.o) \
$(LIB)(amatbd.o) \
$(LIB)(amnsyd.o) \
$(LIB)(amsymd.o) \
$(LIB)(apbebd.o) \
$(LIB)(apbhmd.o) \
$(LIB)(asdiad.o) \
$(LIB)(asgc1d.o) \
$(LIB)(asnsyd.o) \
$(LIB)(assbpd.o) \
$(LIB)(assebd.o) \
$(LIB)(assmbd.o) \
$(LIB)(assymd.o) \
$(LIB)(astr1d.o) \
$(LIB)(axebdd.o) \
$(LIB)(blgc1d.o) \
$(LIB)(bloatd.o) \
$(LIB)(blomhd.o) \
$(LIB)(blomsd.o) \
$(LIB)(bloqhd.o) \
$(LIB)(borhmd.o) \
$(LIB)(borned.o) \
$(LIB)(calpsd.o) \
$(LIB)(calved.o) \
$(LIB)(cappld.o) \
$(LIB)(cavpld.o) \
$(LIB)(ccamad.o) \
$(LIB)(ccmuad.o) \
$(LIB)(cdiacd.o) \
$(LIB)(cdlu1d.o) \
$(LIB)(cdlu2d.o) \
$(LIB)(chin1d.o) \
$(LIB)(chmc1d.o) \
$(LIB)(chms2d.o) \
$(LIB)(chms3d.o) \
$(LIB)(chol1d.o) \
$(LIB)(clatld.o) \
$(LIB)(clatrd.o) \
$(LIB)(clgc1d.o) \
$(LIB)(clgc2d.o) \
$(LIB)(clgc3d.o) \
$(LIB)(clhm1d.o) \
$(LIB)(clvvpd.o) \
$(LIB)(coefd.o) \
$(LIB)(conesd.o) \
$(LIB)(conlud.o) \
$(LIB)(cpssnd.o) \
$(LIB)(crin1d.o) \
$(LIB)(crmc1d.o) \
$(LIB)(crmc3d.o) \
$(LIB)(croc1d.o) \
$(LIB)(croh1d.o) \
$(LIB)(csamad.o) \
$(LIB)(datqr.o) \
$(LIB)(dcrmsd.o) \
$(LIB)(derehd.o) \
$(LIB)(dermsd.o) \
$(LIB)(detetd.o) \
$(LIB)(dethmd.o) \
$(LIB)(dfd.o) \
$(LIB)(dfsd.o) \
$(LIB)(dgra1d.o) \
$(LIB)(dgra2d.o) \
$(LIB)(dmua1d.o) \
$(LIB)(dprov.o) \
$(LIB)(drch1d.o) \
$(LIB)(drchid.o) \
$(LIB)(drcr1d.o) \
$(LIB)(drcr3d.o) \
$(LIB)(drcrhd.o) \
$(LIB)(drcrid.o) \
$(LIB)(drgmsd.o) \
$(LIB)(drhmgd.o) \
$(LIB)(drms1d.o) \
$(LIB)(drms2d.o) \
$(LIB)(drms3d.o) \
$(LIB)(drms4d.o) \
$(LIB)(ea06cd.o) \
$(LIB)(ea08cd.o) \
$(LIB)(ea09cd.o) \
$(LIB)(elepld.o) \
$(LIB)(elesnd.o) \
$(LIB)(elisnd.o) \
$(LIB)(epslod.o) \
$(LIB)(fact1d.o) \
$(LIB)(fusiod.o) \
$(LIB)(gauhmd.o) \
$(LIB)(gausd.o) \
$(LIB)(gcdiad.o) \
$(LIB)(grammd.o) \
$(LIB)(hym2md.o) \
$(LIB)(hymbad.o) \
$(LIB)(hymbsd.o) \
$(LIB)(ichr1d.o) \
$(LIB)(impd.o) \
$(LIB)(impvpd.o) \
$(LIB)(inild.o) \
$(LIB)(initad.o) \
$(LIB)(initfd.o) \
$(LIB)(initmd.o) \
$(LIB)(inpred.o) \
$(LIB)(intexd.o) \
$(LIB)(intm1d.o) \
$(LIB)(inv1cd.o) \
$(LIB)(inv1d.o) \
$(LIB)(inv1gd.o) \
$(LIB)(inv2bd.o) \
$(LIB)(inv2cd.o) \
$(LIB)(inv2d.o) \
$(LIB)(inv2gd.o) \
$(LIB)(inv3cd.o) \
$(LIB)(inv3d.o) \
$(LIB)(inve1d.o) \
$(LIB)(invgad.o) \
$(LIB)(iteind.o) \
$(LIB)(iter1d.o) \
$(LIB)(iter2d.o) \
$(LIB)(jacobd.o) \
$(LIB)(lancmd.o) \
$(LIB)(lanczd.o) \
$(LIB)(lanpsd.o) \
$(LIB)(limbd.o) \
$(LIB)(limid.o) \
$(LIB)(maxb1d.o) \
$(LIB)(maxb2d.o) \
$(LIB)(maxc1d.o) \
$(LIB)(maxc2d.o) \
$(LIB)(maxmcd.o) \
$(LIB)(mc04bd.o) \
$(LIB)(mire1d.o) \
$(LIB)(mire2d.o) \
$(LIB)(mua2pd.o) \
$(LIB)(multid.o) \
$(LIB)(mzab1d.o) \
$(LIB)(mzab2d.o) \
$(LIB)(mzms1d.o) \
$(LIB)(mzms2d.o) \
$(LIB)(nvahmd.o) \
$(LIB)(nvalpd.o) \
$(LIB)(omotd.o) \
$(LIB)(ordred.o) \
$(LIB)(orthmd.o) \
$(LIB)(orthod.o) \
$(LIB)(pcdlid.o) \
$(LIB)(pelcad.o) \
$(LIB)(poincd.o) \
$(LIB)(propld.o) \
$(LIB)(prosnd.o) \
$(LIB)(proswd.o) \
$(LIB)(qrmodd.o) \
$(LIB)(radlid.o) \
$(LIB)(ravvid.o) \
$(LIB)(rela1d.o) \
$(LIB)(rela2d.o) \
$(LIB)(relevd.o) \
$(LIB)(remond.o) \
$(LIB)(renfrd.o) \
$(LIB)(reordd.o) \
$(LIB)(reorld.o) \
$(LIB)(rfd.o) \
$(LIB)(sdb2md.o) \
$(LIB)(secind.o) \
$(LIB)(sgausd.o) \
$(LIB)(simgcd.o) \
$(LIB)(sshm1d.o) \
$(LIB)(ssor1d.o) \
$(LIB)(ssor2d.o) \
$(LIB)(sspa1d.o) \
$(LIB)(sspacd.o) \
$(LIB)(ssphmd.o) \
$(LIB)(tapbed.o) \
$(LIB)(tpaphd.o) \
$(LIB)(tpatrd.o) \
$(LIB)(trahmd.o) \
$(LIB)(transd.o) \
$(LIB)(trapbd.o) \
$(LIB)(traved.o) \
$(LIB)(travid.o) \
$(LIB)(trensd.o) \
$(LIB)(vecsnd.o) \
$(LIB)(vvpdld.o)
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

