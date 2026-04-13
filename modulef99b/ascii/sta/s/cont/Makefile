# Nombre_de_fichiers_.fc : 242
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
$(LIB)(acabam.o) \
$(LIB)(anemzo.o) \
$(LIB)(assecm.o) \
$(LIB)(assmat.o) \
$(LIB)(assmmo.o) \
$(LIB)(assmpr.o) \
$(LIB)(assocd.o) \
$(LIB)(assocr.o) \
$(LIB)(blo1rf.o) \
$(LIB)(blo2is.o) \
$(LIB)(cal2as.o) \
$(LIB)(canbns.o) \
$(LIB)(carfis.o) \
$(LIB)(cdlimi.o) \
$(LIB)(cdunst.o) \
$(LIB)(chandr.o) \
$(LIB)(chanrd.o) \
$(LIB)(chara1.o) \
$(LIB)(charp1.o) \
$(LIB)(chelpl.o) \
$(LIB)(chgbmg.o) \
$(LIB)(chrevo.o) \
$(LIB)(chvdir.o) \
$(LIB)(cisole.o) \
$(LIB)(clasnd.o) \
$(LIB)(classe.o) \
$(LIB)(clbdcl.o) \
$(LIB)(cligcd.o) \
$(LIB)(cliogc.o) \
$(LIB)(cliopr.o) \
$(LIB)(cliprd.o) \
$(LIB)(coct02.o) \
$(LIB)(con2so.o) \
$(LIB)(conden.o) \
$(LIB)(conscl.o) \
$(LIB)(consmc.o) \
$(LIB)(const1.o) \
$(LIB)(consta.o) \
$(LIB)(contct.o) \
$(LIB)(contxn.o) \
$(LIB)(copsig.o) \
$(LIB)(cosmel.o) \
$(LIB)(ctf1nc.o) \
$(LIB)(ctf2an.o) \
$(LIB)(ctf3nf.o) \
$(LIB)(densit.o) \
$(LIB)(deplim.o) \
$(LIB)(detbor.o) \
$(LIB)(detrta.o) \
$(LIB)(dettxm.o) \
$(LIB)(dettxp.o) \
$(LIB)(donctc.o) \
$(LIB)(donfro.o) \
$(LIB)(dongen.o) \
$(LIB)(donncf.o) \
$(LIB)(donncl.o) \
$(LIB)(donnsm.o) \
$(LIB)(doresc.o) \
$(LIB)(doresg.o) \
$(LIB)(ecr001.o) \
$(LIB)(ecr002.o) \
$(LIB)(ecr003.o) \
$(LIB)(ecr004.o) \
$(LIB)(ecr005.o) \
$(LIB)(ecrcal.o) \
$(LIB)(ecrmad.o) \
$(LIB)(ecrmar.o) \
$(LIB)(ecrvcu.o) \
$(LIB)(elalin.o) \
$(LIB)(elasti.o) \
$(LIB)(entcha.o) \
$(LIB)(eqtype.o) \
$(LIB)(equcha.o) \
$(LIB)(errors.o) \
$(LIB)(espere.o) \
$(LIB)(explmg.o) \
$(LIB)(expnop.o) \
$(LIB)(fermer.o) \
$(LIB)(finala.o) \
$(LIB)(forden.o) \
$(LIB)(fordnt.o) \
$(LIB)(frotte.o) \
$(LIB)(genere.o) \
$(LIB)(gsrmod.o) \
$(LIB)(gsrpcd.o) \
$(LIB)(gsrprd.o) \
$(LIB)(gssrpc.o) \
$(LIB)(gssrpr.o) \
$(LIB)(gypt00.o) \
$(LIB)(gypt01.o) \
$(LIB)(gypt02.o) \
$(LIB)(gypt03.o) \
$(LIB)(gypt04.o) \
$(LIB)(gypt05.o) \
$(LIB)(gyptii.o) \
$(LIB)(hpas.o) \
$(LIB)(idnota.o) \
$(LIB)(idtano.o) \
$(LIB)(imct3c.o) \
$(LIB)(imctf2.o) \
$(LIB)(imctfd.o) \
$(LIB)(imctfr.o) \
$(LIB)(impcar.o) \
$(LIB)(impdep.o) \
$(LIB)(impr00.o) \
$(LIB)(impr01.o) \
$(LIB)(impr02.o) \
$(LIB)(impr03.o) \
$(LIB)(imprcf.o) \
$(LIB)(imprch.o) \
$(LIB)(imprcl.o) \
$(LIB)(impsig.o) \
$(LIB)(imreac.o) \
$(LIB)(imreag.o) \
$(LIB)(imresi.o) \
$(LIB)(imtype.o) \
$(LIB)(inidel.o) \
$(LIB)(initdl.o) \
$(LIB)(initdm.o) \
$(LIB)(initia.o) \
$(LIB)(l1nldf.o) \
$(LIB)(lecang.o) \
$(LIB)(lecgin.o) \
$(LIB)(lecnop.o) \
$(LIB)(lecsgr.o) \
$(LIB)(lectvc.o) \
$(LIB)(lecvcu.o) \
$(LIB)(lecxmu.o) \
$(LIB)(leelem.o) \
$(LIB)(legcar.o) \
$(LIB)(legent.o) \
$(LIB)(legrea.o) \
$(LIB)(lifono.o) \
$(LIB)(limigy.o) \
$(LIB)(linop1.o) \
$(LIB)(linopo.o) \
$(LIB)(lircap.o) \
$(LIB)(lmnldf.o) \
$(LIB)(lseuil.o) \
$(LIB)(mancnc.o) \
$(LIB)(matrel.o) \
$(LIB)(mixte.o) \
$(LIB)(nbip.o) \
$(LIB)(nopimp.o) \
$(LIB)(norefe.o) \
$(LIB)(numate.o) \
$(LIB)(nwamat.o) \
$(LIB)(optmgc.o) \
$(LIB)(optomg.o) \
$(LIB)(pagina.o) \
$(LIB)(preres.o) \
$(LIB)(prin00.o) \
$(LIB)(prin01.o) \
$(LIB)(prin02.o) \
$(LIB)(prin03.o) \
$(LIB)(prin04.o) \
$(LIB)(prin05.o) \
$(LIB)(prin15.o) \
$(LIB)(print0.o) \
$(LIB)(print1.o) \
$(LIB)(print2.o) \
$(LIB)(print3.o) \
$(LIB)(print4.o) \
$(LIB)(quexco.o) \
$(LIB)(quexg0.o) \
$(LIB)(quexg1.o) \
$(LIB)(quexg2.o) \
$(LIB)(quexg3.o) \
$(LIB)(quexg4.o) \
$(LIB)(quexg5.o) \
$(LIB)(quexg6.o) \
$(LIB)(quexg7.o) \
$(LIB)(quexg8.o) \
$(LIB)(quexg9.o) \
$(LIB)(quexga.o) \
$(LIB)(quexgb.o) \
$(LIB)(quexgc.o) \
$(LIB)(quexh8.o) \
$(LIB)(quexha.o) \
$(LIB)(quexhb.o) \
$(LIB)(rangnd.o) \
$(LIB)(reacpc.o) \
$(LIB)(reactm.o) \
$(LIB)(reactp.o) \
$(LIB)(recchr.o) \
$(LIB)(recodl.o) \
$(LIB)(recoor.o) \
$(LIB)(recoxy.o) \
$(LIB)(rectxn.o) \
$(LIB)(refeb4.o) \
$(LIB)(refefr.o) \
$(LIB)(remnod.o) \
$(LIB)(remval.o) \
$(LIB)(res1gs.o) \
$(LIB)(res2gc.o) \
$(LIB)(reseqm.o) \
$(LIB)(reseqp.o) \
$(LIB)(resglm.o) \
$(LIB)(resglp.o) \
$(LIB)(residm.o) \
$(LIB)(residp.o) \
$(LIB)(resini.o) \
$(LIB)(resogc.o) \
$(LIB)(resola.o) \
$(LIB)(resolc.o) \
$(LIB)(resold.o) \
$(LIB)(resolg.o) \
$(LIB)(resolv.o) \
$(LIB)(resolx.o) \
$(LIB)(resomd.o) \
$(LIB)(resopc.o) \
$(LIB)(resopd.o) \
$(LIB)(respon.o) \
$(LIB)(retorn.o) \
$(LIB)(rlemke.o) \
$(LIB)(rmnofr.o) \
$(LIB)(rotacl.o) \
$(LIB)(rotaff.o) \
$(LIB)(rotamm.o) \
$(LIB)(rotamp.o) \
$(LIB)(rotatb.o) \
$(LIB)(rotinb.o) \
$(LIB)(rotinm.o) \
$(LIB)(rotinp.o) \
$(LIB)(rsigma.o) \
$(LIB)(secmr1.o) \
$(LIB)(sminit.o) \
$(LIB)(sminiu.o) \
$(LIB)(supsfr.o) \
$(LIB)(suptxn.o) \
$(LIB)(theata.o) \
$(LIB)(titol.o) \
$(LIB)(touche.o) \
$(LIB)(tramat.o) \
$(LIB)(triele.o) \
$(LIB)(trivcu.o) \
$(LIB)(tstcom.o) \
$(LIB)(tsttab.o) \
$(LIB)(veblxy.o) \
$(LIB)(vendxy.o) \
$(LIB)(vtzero.o) \
$(LIB)(youpoi.o)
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

