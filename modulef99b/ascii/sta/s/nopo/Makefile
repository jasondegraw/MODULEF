# Nombre_de_fichiers_.fc : 182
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
$(LIB)(adpnop.o) \
$(LIB)(affpro.o) \
$(LIB)(akhh1.o) \
$(LIB)(akhh2.o) \
$(LIB)(akhh3.o) \
$(LIB)(akhh4.o) \
$(LIB)(akhh5.o) \
$(LIB)(akhh6.o) \
$(LIB)(akhh61.o) \
$(LIB)(akhh62.o) \
$(LIB)(akhh63.o) \
$(LIB)(akhh64.o) \
$(LIB)(akhh7.o) \
$(LIB)(akhh8.o) \
$(LIB)(akhhat.o) \
$(LIB)(angle1.o) \
$(LIB)(angle2.o) \
$(LIB)(angle5.o) \
$(LIB)(arbre.o) \
$(LIB)(areper.o) \
$(LIB)(aretfa.o) \
$(LIB)(caret2.o) \
$(LIB)(cface3.o) \
$(LIB)(codefa.o) \
$(LIB)(colare.o) \
$(LIB)(colcfa.o) \
$(LIB)(colde1.o) \
$(LIB)(colde2.o) \
$(LIB)(coldec.o) \
$(LIB)(colel1.o) \
$(LIB)(colels.o) \
$(LIB)(colfa1.o) \
$(LIB)(colfac.o) \
$(LIB)(colign.o) \
$(LIB)(colnop.o) \
$(LIB)(colres.o) \
$(LIB)(comno5.o) \
$(LIB)(conop5.o) \
$(LIB)(conopo.o) \
$(LIB)(cordro.o) \
$(LIB)(corfa3.o) \
$(LIB)(corfa4.o) \
$(LIB)(coule1.o) \
$(LIB)(coule2.o) \
$(LIB)(crno2d.o) \
$(LIB)(dechex.o) \
$(LIB)(decpen.o) \
$(LIB)(decqua.o) \
$(LIB)(decseg.o) \
$(LIB)(dectet.o) \
$(LIB)(dectri.o) \
$(LIB)(defnop.o) \
$(LIB)(dilnop.o) \
$(LIB)(dpent1.o) \
$(LIB)(elimn1.o) \
$(LIB)(elimno.o) \
$(LIB)(fachex.o) \
$(LIB)(facpen.o) \
$(LIB)(facper.o) \
$(LIB)(factet.o) \
$(LIB)(fanop3.o) \
$(LIB)(fastpg.o) \
$(LIB)(fegale.o) \
$(LIB)(fotasd.o) \
$(LIB)(fslvl.o) \
$(LIB)(geodet.o) \
$(LIB)(gibb1.o) \
$(LIB)(gibb2.o) \
$(LIB)(gibb3.o) \
$(LIB)(gibb4.o) \
$(LIB)(gibb5.o) \
$(LIB)(gibb6.o) \
$(LIB)(gibb7.o) \
$(LIB)(gibb8.o) \
$(LIB)(gibb9.o) \
$(LIB)(gibbs.o) \
$(LIB)(groom1.o) \
$(LIB)(grooms.o) \
$(LIB)(hexint.o) \
$(LIB)(ifac.o) \
$(LIB)(infono.o) \
$(LIB)(intrno.o) \
$(LIB)(lirlig.o) \
$(LIB)(listes.o) \
$(LIB)(lpgdn.o) \
$(LIB)(maobje.o) \
$(LIB)(matnop.o) \
$(LIB)(mesele.o) \
$(LIB)(meselh.o) \
$(LIB)(meselp.o) \
$(LIB)(meselq.o) \
$(LIB)(meselt.o) \
$(LIB)(modno1.o) \
$(LIB)(modnop.o) \
$(LIB)(nosfac.o) \
$(LIB)(nosnar.o) \
$(LIB)(nounop.o) \
$(LIB)(numfac.o) \
$(LIB)(numhex.o) \
$(LIB)(numint.o) \
$(LIB)(numix1.o) \
$(LIB)(numix2.o) \
$(LIB)(numix3.o) \
$(LIB)(numlig.o) \
$(LIB)(nummix.o) \
$(LIB)(numpen.o) \
$(LIB)(numqua.o) \
$(LIB)(numseg.o) \
$(LIB)(numtet.o) \
$(LIB)(numtri.o) \
$(LIB)(optdfx.o) \
$(LIB)(optmul.o) \
$(LIB)(peauas.o) \
$(LIB)(penint.o) \
$(LIB)(poico1.o) \
$(LIB)(poicon.o) \
$(LIB)(profi1.o) \
$(LIB)(profi2.o) \
$(LIB)(profi3.o) \
$(LIB)(profii.o) \
$(LIB)(proje2.o) \
$(LIB)(projer.o) \
$(LIB)(qualn1.o) \
$(LIB)(qualno.o) \
$(LIB)(rcpnt1.o) \
$(LIB)(rcpnt2.o) \
$(LIB)(rcpnts.o) \
$(LIB)(rcpop1.o) \
$(LIB)(rec2t5.o) \
$(LIB)(rec3t5.o) \
$(LIB)(reccod.o) \
$(LIB)(recmai.o) \
$(LIB)(recof4.o) \
$(LIB)(recofc.o) \
$(LIB)(recolc.o) \
$(LIB)(recosd.o) \
$(LIB)(recot0.o) \
$(LIB)(recot1.o) \
$(LIB)(recot2.o) \
$(LIB)(recot3.o) \
$(LIB)(recot4.o) \
$(LIB)(refco2.o) \
$(LIB)(refco3.o) \
$(LIB)(refhex.o) \
$(LIB)(refnop.o) \
$(LIB)(refpen.o) \
$(LIB)(refpoi.o) \
$(LIB)(refqua.o) \
$(LIB)(refseg.o) \
$(LIB)(reftet.o) \
$(LIB)(reftri.o) \
$(LIB)(renuel.o) \
$(LIB)(renum.o) \
$(LIB)(renum1.o) \
$(LIB)(renum2.o) \
$(LIB)(renumt.o) \
$(LIB)(renus.o) \
$(LIB)(retare.o) \
$(LIB)(retcol.o) \
$(LIB)(retrin.o) \
$(LIB)(rotnop.o) \
$(LIB)(sauver.o) \
$(LIB)(selepo.o) \
$(LIB)(sigvol.o) \
$(LIB)(symnop.o) \
$(LIB)(taipro.o) \
$(LIB)(tetint.o) \
$(LIB)(tranop.o) \
$(LIB)(tranp1.o) \
$(LIB)(tranq1.o) \
$(LIB)(tranr1.o) \
$(LIB)(trcoa2.o) \
$(LIB)(trcoa3.o) \
$(LIB)(trcoa4.o) \
$(LIB)(trcoac.o) \
$(LIB)(trcsom.o) \
$(LIB)(tri4.o) \
$(LIB)(trico1.o) \
$(LIB)(trih00.o) \
$(LIB)(vervol.o) \
$(LIB)(volu2d.o) \
$(LIB)(volu3d.o)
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

