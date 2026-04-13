# Nombre_de_fichiers_.fc : 110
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
$(LIB)(acqare.o) \
$(LIB)(ajulog.o) \
$(LIB)(axeref.o) \
$(LIB)(boupoi.o) \
$(LIB)(caldis.o) \
$(LIB)(caliso.o) \
$(LIB)(calpot.o) \
$(LIB)(calvec.o) \
$(LIB)(carete.o) \
$(LIB)(colis3.o) \
$(LIB)(conax3.o) \
$(LIB)(cono3d.o) \
$(LIB)(coor3d.o) \
$(LIB)(coorel.o) \
$(LIB)(coorsp.o) \
$(LIB)(copnfr.o) \
$(LIB)(copo3d.o) \
$(LIB)(coposh.o) \
$(LIB)(coulrf.o) \
$(LIB)(criqua.o) \
$(LIB)(cutcar.o) \
$(LIB)(defarv.o) \
$(LIB)(defaxe.o) \
$(LIB)(denorm.o) \
$(LIB)(depl2.o) \
$(LIB)(depla.o) \
$(LIB)(dg.o) \
$(LIB)(dialx2.o) \
$(LIB)(distcg.o) \
$(LIB)(dlblks.o) \
$(LIB)(drwcut.o) \
$(LIB)(dsposg.o) \
$(LIB)(ecref.o) \
$(LIB)(ecref1.o) \
$(LIB)(editax.o) \
$(LIB)(elecut.o) \
$(LIB)(extpea.o) \
$(LIB)(faccut.o) \
$(LIB)(flech3.o) \
$(LIB)(fyy.o) \
$(LIB)(fzz.o) \
$(LIB)(iniax3.o) \
$(LIB)(inicol.o) \
$(LIB)(intlp1.o) \
$(LIB)(kar.o) \
$(LIB)(kelare.o) \
$(LIB)(klipp.o) \
$(LIB)(knaxin.o) \
$(LIB)(kodrvb.o) \
$(LIB)(konax1.o) \
$(LIB)(lcaras.o) \
$(LIB)(lema2.o) \
$(LIB)(lemano.o) \
$(LIB)(lesol1.o) \
$(LIB)(lesol2.o) \
$(LIB)(lesol3.o) \
$(LIB)(lesolu.o) \
$(LIB)(lin32.o) \
$(LIB)(msqcla.o) \
$(LIB)(mtir.o) \
$(LIB)(ncode.o) \
$(LIB)(nforbe.o) \
$(LIB)(ouinon.o) \
$(LIB)(plaleg.o) \
$(LIB)(plncut.o) \
$(LIB)(pntvis.o) \
$(LIB)(qcara.o) \
$(LIB)(rechx.o) \
$(LIB)(rempma.o) \
$(LIB)(rpons.o) \
$(LIB)(segesp.o) \
$(LIB)(segt2d.o) \
$(LIB)(segt3d.o) \
$(LIB)(sewibx.o) \
$(LIB)(sewiby.o) \
$(LIB)(sewrbx.o) \
$(LIB)(sewrby.o) \
$(LIB)(shfy1.o) \
$(LIB)(tax3d.o) \
$(LIB)(tfds2.o) \
$(LIB)(tgradx.o) \
$(LIB)(trelem.o) \
$(LIB)(trfene.o) \
$(LIB)(trmasq.o) \
$(LIB)(trmsq3.o) \
$(LIB)(trnofe.o) \
$(LIB)(trrest.o) \
$(LIB)(trsauv.o) \
$(LIB)(tstffv.o) \
$(LIB)(txyz3d.o) \
$(LIB)(ucmuob.o) \
$(LIB)(v3daff.o) \
$(LIB)(v3dfxy.o) \
$(LIB)(v3din.o) \
$(LIB)(v3dz1.o) \
$(LIB)(v3dz2.o) \
$(LIB)(vitcut.o) \
$(LIB)(willit.o) \
$(LIB)(wrigtt.o) \
$(LIB)(xcara.o) \
$(LIB)(xecleg.o) \
$(LIB)(xtra.o) \
$(LIB)(xyborn.o) \
$(LIB)(xypar.o) \
$(LIB)(zborn.o) \
$(LIB)(zomtrn.o) \
$(LIB)(zoomdf.o) \
$(LIB)(zoommo.o) \
$(LIB)(zoompl.o) \
$(LIB)(zpush.o)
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

