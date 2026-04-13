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
$(LIB)(affnop.o) \
$(LIB)(aigdet.o) \
$(LIB)(aigint.o) \
$(LIB)(aigmov.o) \
$(LIB)(aigqua.o) \
$(LIB)(aigswa.o) \
$(LIB)(aigu11.o) \
$(LIB)(aigu12.o) \
$(LIB)(aigu13.o) \
$(LIB)(aigu14.o) \
$(LIB)(aigun0.o) \
$(LIB)(aigun2.o) \
$(LIB)(aigun3.o) \
$(LIB)(aiguno.o) \
$(LIB)(airetr.o) \
$(LIB)(angvec.o) \
$(LIB)(apnopo.o) \
$(LIB)(arevoi.o) \
$(LIB)(arithm.o) \
$(LIB)(autom1.o) \
$(LIB)(autom2.o) \
$(LIB)(autom3.o) \
$(LIB)(automa.o) \
$(LIB)(boite4.o) \
$(LIB)(bonang.o) \
$(LIB)(bonqua.o) \
$(LIB)(boul2.o) \
$(LIB)(boule.o) \
$(LIB)(calang.o) \
$(LIB)(calcom.o) \
$(LIB)(calcon.o) \
$(LIB)(calrce.o) \
$(LIB)(caret3.o) \
$(LIB)(catmul.o) \
$(LIB)(charpo.o) \
$(LIB)(chngno.o) \
$(LIB)(chxseg.o) \
$(LIB)(cle.o) \
$(LIB)(cocarr.o) \
$(LIB)(cocofr.o) \
$(LIB)(cogeco.o) \
$(LIB)(comn54.o) \
$(LIB)(compat.o) \
$(LIB)(concon.o) \
$(LIB)(consn5.o) \
$(LIB)(conto2.o) \
$(LIB)(cosang.o) \
$(LIB)(cosico.o) \
$(LIB)(cquad1.o) \
$(LIB)(cquad3.o) \
$(LIB)(decpar.o) \
$(LIB)(depile.o) \
$(LIB)(discar.o) \
$(LIB)(echeli.o) \
$(LIB)(echenb.o) \
$(LIB)(elptcm.o) \
$(LIB)(empile.o) \
$(LIB)(espcon.o) \
$(LIB)(espvoi.o) \
$(LIB)(forare.o) \
$(LIB)(geomet.o) \
$(LIB)(impco.o) \
$(LIB)(iniabr.o) \
$(LIB)(inicon.o) \
$(LIB)(inipo2.o) \
$(LIB)(initri.o) \
$(LIB)(insare.o) \
$(LIB)(inscle.o) \
$(LIB)(inspnt.o) \
$(LIB)(inspoi.o) \
$(LIB)(insseg.o) \
$(LIB)(instri.o) \
$(LIB)(interf.o) \
$(LIB)(kalang.o) \
$(LIB)(lelswa.o) \
$(LIB)(lirher.o) \
$(LIB)(majfro.o) \
$(LIB)(majtri.o) \
$(LIB)(marque.o) \
$(LIB)(mesqua.o) \
$(LIB)(mjscon.o) \
$(LIB)(modnum.o) \
$(LIB)(n5qn5t.o) \
$(LIB)(nbelpo.o) \
$(LIB)(nbfils.o) \
$(LIB)(neladj.o) \
$(LIB)(noqadj.o) \
$(LIB)(notr3t.o) \
$(LIB)(nouvno.o) \
$(LIB)(nouvpo.o) \
$(LIB)(nufr.o) \
$(LIB)(numel.o) \
$(LIB)(pasref.o) \
$(LIB)(pente5.o) \
$(LIB)(pigra.o) \
$(LIB)(pigra1.o) \
$(LIB)(poelso.o) \
$(LIB)(poiadm.o) \
$(LIB)(poiare.o) \
$(LIB)(poinfr.o) \
$(LIB)(poinin.o) \
$(LIB)(poitra.o) \
$(LIB)(qdrglr.o) \
$(LIB)(qua2t1.o) \
$(LIB)(qua2tr.o) \
$(LIB)(qua4t1.o) \
$(LIB)(qua4tr.o) \
$(LIB)(quacoo.o) \
$(LIB)(quadde.o) \
$(LIB)(quadra.o) \
$(LIB)(quadtr.o) \
$(LIB)(quadun.o) \
$(LIB)(raffin.o) \
$(LIB)(rajcan.o) \
$(LIB)(rchcan.o) \
$(LIB)(rchcle.o) \
$(LIB)(rchfr2.o) \
$(LIB)(rchseg.o) \
$(LIB)(recoei.o) \
$(LIB)(rectab.o) \
$(LIB)(regbar.o) \
$(LIB)(regma2.o) \
$(LIB)(regpof.o) \
$(LIB)(regpoi.o) \
$(LIB)(regtri.o) \
$(LIB)(retod1.o) \
$(LIB)(retod2.o) \
$(LIB)(retodi.o) \
$(LIB)(segiso.o) \
$(LIB)(segmde.o) \
$(LIB)(segmun.o) \
$(LIB)(seled3.o) \
$(LIB)(sinang.o) \
$(LIB)(soface.o) \
$(LIB)(somide.o) \
$(LIB)(sommin.o) \
$(LIB)(strata.o) \
$(LIB)(strate.o) \
$(LIB)(sunoc1.o) \
$(LIB)(sunoco.o) \
$(LIB)(supcle.o) \
$(LIB)(suppno.o) \
$(LIB)(suppnt.o) \
$(LIB)(suppr1.o) \
$(LIB)(suppr2.o) \
$(LIB)(suppr3.o) \
$(LIB)(suppr4.o) \
$(LIB)(suppr5.o) \
$(LIB)(suppr6.o) \
$(LIB)(supseg.o) \
$(LIB)(swacoi.o) \
$(LIB)(swapar.o) \
$(LIB)(swasui.o) \
$(LIB)(swatri.o) \
$(LIB)(tabar2.o) \
$(LIB)(tabvoi.o) \
$(LIB)(taille.o) \
$(LIB)(taslo2.o) \
$(LIB)(taspoi.o) \
$(LIB)(tass2b.o) \
$(LIB)(testi1.o) \
$(LIB)(tetdep.o) \
$(LIB)(tn3d2d.o) \
$(LIB)(topolm.o) \
$(LIB)(trgdeb.o) \
$(LIB)(triade.o) \
$(LIB)(trian2.o) \
$(LIB)(trianq.o) \
$(LIB)(triau1.o) \
$(LIB)(triaun.o) \
$(LIB)(tribou.o) \
$(LIB)(trican.o) \
$(LIB)(tricoo.o) \
$(LIB)(tridep.o) \
$(LIB)(trifr2.o) \
$(LIB)(trifr3.o) \
$(LIB)(trifro.o) \
$(LIB)(trigeo.o) \
$(LIB)(trihe0.o) \
$(LIB)(trihe1.o) \
$(LIB)(trihe2.o) \
$(LIB)(trihe3.o) \
$(LIB)(trihe4.o) \
$(LIB)(trihea.o) \
$(LIB)(triher.o) \
$(LIB)(triiso.o) \
$(LIB)(trisur.o) \
$(LIB)(tronoe.o) \
$(LIB)(trtr3t.o) \
$(LIB)(tuyau.o) \
$(LIB)(vemail.o) \
$(LIB)(vertac.o) \
$(LIB)(vertak.o) \
$(LIB)(voitri.o)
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

