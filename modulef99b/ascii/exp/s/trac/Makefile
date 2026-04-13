# Nombre_de_fichiers_.fc : 151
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
$(LIB)(analb4.o) \
$(LIB)(boucoo.o) \
$(LIB)(calpro.o) \
$(LIB)(calreg.o) \
$(LIB)(calval.o) \
$(LIB)(carpln.o) \
$(LIB)(cefpln.o) \
$(LIB)(chacou.o) \
$(LIB)(charef.o) \
$(LIB)(chgref.o) \
$(LIB)(cmaipl.o) \
$(LIB)(cndpln.o) \
$(LIB)(cocarf.o) \
$(LIB)(coliso.o) \
$(LIB)(conarf.o) \
$(LIB)(consac.o) \
$(LIB)(consar.o) \
$(LIB)(coordo.o) \
$(LIB)(couaff.o) \
$(LIB)(couptr.o) \
$(LIB)(creper.o) \
$(LIB)(debsft.o) \
$(LIB)(defgra.o) \
$(LIB)(defgri.o) \
$(LIB)(defgrx.o) \
$(LIB)(defgry.o) \
$(LIB)(defvis.o) \
$(LIB)(deobpv.o) \
$(LIB)(f3d2d.o) \
$(LIB)(finsft.o) \
$(LIB)(foncal.o) \
$(LIB)(hachu3.o) \
$(LIB)(hachun.o) \
$(LIB)(inibas.o) \
$(LIB)(iniiso.o) \
$(LIB)(initra.o) \
$(LIB)(isocou.o) \
$(LIB)(isopge.o) \
$(LIB)(isopie.o) \
$(LIB)(isopis.o) \
$(LIB)(isople.o) \
$(LIB)(isopmm.o) \
$(LIB)(isopva.o) \
$(LIB)(largpo.o) \
$(LIB)(legis3.o) \
$(LIB)(legmc3.o) \
$(LIB)(legvi3.o) \
$(LIB)(maicut.o) \
$(LIB)(mesag0.o) \
$(LIB)(ordtra.o) \
$(LIB)(perno5.o) \
$(LIB)(prmuam.o) \
$(LIB)(ptmail.o) \
$(LIB)(refeco.o) \
$(LIB)(refefe.o) \
$(LIB)(refenx.o) \
$(LIB)(refetr.o) \
$(LIB)(refshr.o) \
$(LIB)(refsof.o) \
$(LIB)(reftra.o) \
$(LIB)(reglin.o) \
$(LIB)(regpro.o) \
$(LIB)(rtab1b.o) \
$(LIB)(selecc.o) \
$(LIB)(soffin.o) \
$(LIB)(sofope.o) \
$(LIB)(swap.o) \
$(LIB)(symb2.o) \
$(LIB)(symsof.o) \
$(LIB)(tnopo2.o) \
$(LIB)(traaxe.o) \
$(LIB)(tracge.o) \
$(LIB)(tracle.o) \
$(LIB)(tracma.o) \
$(LIB)(tracut.o) \
$(LIB)(traeq2.o) \
$(LIB)(trafle.o) \
$(LIB)(trakou.o) \
$(LIB)(trapge.o) \
$(LIB)(traret.o) \
$(LIB)(trarsh.o) \
$(LIB)(trastd.o) \
$(LIB)(trc3va.o) \
$(LIB)(trcnd3.o) \
$(LIB)(trcole.o) \
$(LIB)(trcomm.o) \
$(LIB)(trcroi.o) \
$(LIB)(trflmm.o) \
$(LIB)(trflux.o) \
$(LIB)(trfoan.o) \
$(LIB)(trgege.o) \
$(LIB)(trgemm.o) \
$(LIB)(trgeom.o) \
$(LIB)(tridis.o) \
$(LIB)(tris3d.o) \
$(LIB)(trisle.o) \
$(LIB)(trismm.o) \
$(LIB)(triso3.o) \
$(LIB)(trisop.o) \
$(LIB)(trlege.o) \
$(LIB)(trmaco.o) \
$(LIB)(trmc3g.o) \
$(LIB)(trmc3i.o) \
$(LIB)(trmc3t.o) \
$(LIB)(trmc3v.o) \
$(LIB)(trmcfl.o) \
$(LIB)(trmcge.o) \
$(LIB)(trmcie.o) \
$(LIB)(trmcis.o) \
$(LIB)(trmcle.o) \
$(LIB)(trmcmm.o) \
$(LIB)(trmcnd.o) \
$(LIB)(trmcou.o) \
$(LIB)(trmcsh.o) \
$(LIB)(trmcst.o) \
$(LIB)(trmctr.o) \
$(LIB)(trmcva.o) \
$(LIB)(trmcvi.o) \
$(LIB)(trmenu.o) \
$(LIB)(trmndt.o) \
$(LIB)(trndt3.o) \
$(LIB)(trnoca.o) \
$(LIB)(trnode.o) \
$(LIB)(trnodi.o) \
$(LIB)(trnoge.o) \
$(LIB)(trnoi3.o) \
$(LIB)(trnoie.o) \
$(LIB)(trnol3.o) \
$(LIB)(trnole.o) \
$(LIB)(trnom3.o) \
$(LIB)(trnoma.o) \
$(LIB)(trnomm.o) \
$(LIB)(trnon3.o) \
$(LIB)(trnonu.o) \
$(LIB)(trnopo.o) \
$(LIB)(trnosh.o) \
$(LIB)(trnotr.o) \
$(LIB)(trpoin.o) \
$(LIB)(trpole.o) \
$(LIB)(trpopo.o) \
$(LIB)(trsom.o) \
$(LIB)(trstfl.o) \
$(LIB)(trstge.o) \
$(LIB)(trstle.o) \
$(LIB)(trstmm.o) \
$(LIB)(trstre.o) \
$(LIB)(trteis.o) \
$(LIB)(trtemm.o) \
$(LIB)(trvi3d.o) \
$(LIB)(veri23.o) \
$(LIB)(vrfref.o)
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

isopie.f:../include/key_board.ins 
	touch $@
trakou.f:../include/key_board.ins 
	touch $@
trflux.f:../include/key_board.ins 
	touch $@
trgeom.f:../include/key_board.ins 
	touch $@
trmaco.f:../include/key_board.ins 
	touch $@
trmc3g.f:../include/key_board.ins 
	touch $@
trmcge.f:../include/key_board.ins 
	touch $@
trnopo.f:../include/key_board.ins 
	touch $@
trpoin.f:../include/key_board.ins 
	touch $@
trstre.f:../include/key_board.ins 
	touch $@
