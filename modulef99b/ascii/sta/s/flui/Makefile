# Nombre_de_fichiers_.fc : 178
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
$(LIB)(adjeq2.o) \
$(LIB)(affect.o) \
$(LIB)(afq2d0.o) \
$(LIB)(alem.o) \
$(LIB)(alm.o) \
$(LIB)(amata.o) \
$(LIB)(apnoel.o) \
$(LIB)(assef.o) \
$(LIB)(assemb.o) \
$(LIB)(assesm.o) \
$(LIB)(assest.o) \
$(LIB)(assmuv.o) \
$(LIB)(asstok.o) \
$(LIB)(biw.o) \
$(LIB)(bord1.o) \
$(LIB)(bord11.o) \
$(LIB)(bord12.o) \
$(LIB)(bord13.o) \
$(LIB)(bord2.o) \
$(LIB)(bord3.o) \
$(LIB)(bord31.o) \
$(LIB)(calah1.o) \
$(LIB)(calal2.o) \
$(LIB)(calaux.o) \
$(LIB)(calbpt.o) \
$(LIB)(calbu.o) \
$(LIB)(calbu1.o) \
$(LIB)(calbvi.o) \
$(LIB)(calcri.o) \
$(LIB)(calcsi.o) \
$(LIB)(calf.o) \
$(LIB)(calgn.o) \
$(LIB)(calira.o) \
$(LIB)(calmat.o) \
$(LIB)(calnor.o) \
$(LIB)(calnw1.o) \
$(LIB)(calpsi.o) \
$(LIB)(calptr.o) \
$(LIB)(caltes.o) \
$(LIB)(calu.o) \
$(LIB)(calupw.o) \
$(LIB)(calvit.o) \
$(LIB)(calzn.o) \
$(LIB)(caraq1.o) \
$(LIB)(caraq2.o) \
$(LIB)(carotu.o) \
$(LIB)(carotv.o) \
$(LIB)(carq2c.o) \
$(LIB)(cauta.o) \
$(LIB)(cautav.o) \
$(LIB)(cholek.o) \
$(LIB)(clnopd.o) \
$(LIB)(clvit.o) \
$(LIB)(coadje.o) \
$(LIB)(coclbl.o) \
$(LIB)(codecp.o) \
$(LIB)(codecr.o) \
$(LIB)(codecv.o) \
$(LIB)(coefbp.o) \
$(LIB)(coeffu.o) \
$(LIB)(coefpr.o) \
$(LIB)(cointe.o) \
$(LIB)(cojaco.o) \
$(LIB)(colmua.o) \
$(LIB)(conlim.o) \
$(LIB)(copoin.o) \
$(LIB)(cosb.o) \
$(LIB)(cotabm.o) \
$(LIB)(coupx.o) \
$(LIB)(damian.o) \
$(LIB)(delta0.o) \
$(LIB)(deltap.o) \
$(LIB)(derp.o) \
$(LIB)(desreb.o) \
$(LIB)(diderj.o) \
$(LIB)(dietat.o) \
$(LIB)(digrco.o) \
$(LIB)(diprod.o) \
$(LIB)(diropt.o) \
$(LIB)(dobflu.o) \
$(LIB)(dq2dro.o) \
$(LIB)(dzrpsi.o) \
$(LIB)(ecb4.o) \
$(LIB)(ecmua5.o) \
$(LIB)(errel2.o) \
$(LIB)(errore.o) \
$(LIB)(fd2p1d.o) \
$(LIB)(fd2p2d.o) \
$(LIB)(fd2q29.o) \
$(LIB)(fdap1d.o) \
$(LIB)(feuarb.o) \
$(LIB)(finben.o) \
$(LIB)(flvzvr.o) \
$(LIB)(frap1c.o) \
$(LIB)(frap1o.o) \
$(LIB)(frap1p.o) \
$(LIB)(fsap1c.o) \
$(LIB)(fsap1o.o) \
$(LIB)(fsap1p.o) \
$(LIB)(gradzr.o) \
$(LIB)(imtabm.o) \
$(LIB)(influx.o) \
$(LIB)(iniben.o) \
$(LIB)(inita8.o) \
$(LIB)(inizio.o) \
$(LIB)(ja1uq2.o) \
$(LIB)(leb4.o) \
$(LIB)(lecnta.o) \
$(LIB)(lectas.o) \
$(LIB)(lemua5.o) \
$(LIB)(liimpr.o) \
$(LIB)(ncdiri.o) \
$(LIB)(ncdive.o) \
$(LIB)(ncgene.o) \
$(LIB)(ncstok.o) \
$(LIB)(nivpso.o) \
$(LIB)(nskinc.o) \
$(LIB)(nsnce0.o) \
$(LIB)(nsncev.o) \
$(LIB)(nsncgj.o) \
$(LIB)(nsncs0.o) \
$(LIB)(nsncst.o) \
$(LIB)(nspoax.o) \
$(LIB)(nsq2ca.o) \
$(LIB)(o7prep.o) \
$(LIB)(ordarb.o) \
$(LIB)(pdivh.o) \
$(LIB)(poiarb.o) \
$(LIB)(prcldi.o) \
$(LIB)(pre1q2.o) \
$(LIB)(pre2q2.o) \
$(LIB)(precq2.o) \
$(LIB)(preril.o) \
$(LIB)(presq2.o) \
$(LIB)(prp1q2.o) \
$(LIB)(prparb.o) \
$(LIB)(prpfq2.o) \
$(LIB)(prpres.o) \
$(LIB)(punfig.o) \
$(LIB)(punfij.o) \
$(LIB)(punfir.o) \
$(LIB)(q2div0.o) \
$(LIB)(relprj.o) \
$(LIB)(ropt.o) \
$(LIB)(sdcop.o) \
$(LIB)(secmem.o) \
$(LIB)(smcaq2.o) \
$(LIB)(sob.o) \
$(LIB)(solcal.o) \
$(LIB)(spacca.o) \
$(LIB)(stidup.o) \
$(LIB)(stipdu.o) \
$(LIB)(stiuqm.o) \
$(LIB)(stoker.o) \
$(LIB)(tabpsi.o) \
$(LIB)(taefl1.o) \
$(LIB)(taefl2.o) \
$(LIB)(taefl3.o) \
$(LIB)(taefl4.o) \
$(LIB)(taeflu.o) \
$(LIB)(tanov1.o) \
$(LIB)(tanov2.o) \
$(LIB)(tanov3.o) \
$(LIB)(tanov4.o) \
$(LIB)(tanov6.o) \
$(LIB)(tanovo.o) \
$(LIB)(tchbq2.o) \
$(LIB)(tracef.o) \
$(LIB)(tracfr.o) \
$(LIB)(traco.o) \
$(LIB)(tradq2.o) \
$(LIB)(trafro.o) \
$(LIB)(trsd.o) \
$(LIB)(tufear.o) \
$(LIB)(vipocv.o) \
$(LIB)(vispsi.o) \
$(LIB)(visvit.o) \
$(LIB)(zerow.o)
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

