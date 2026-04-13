# Nombre_de_fichiers_.fc : 142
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
$(LIB)(banfac.o) \
$(LIB)(banslv.o) \
$(LIB)(bspli1.o) \
$(LIB)(bspli2.o) \
$(LIB)(bspli3.o) \
$(LIB)(bspli4.o) \
$(LIB)(bspli5.o) \
$(LIB)(bspli6.o) \
$(LIB)(bsplin.o) \
$(LIB)(bspnop.o) \
$(LIB)(calmai.o) \
$(LIB)(caret.o) \
$(LIB)(caret1.o) \
$(LIB)(cbltab.o) \
$(LIB)(charco.o) \
$(LIB)(cheinv.o) \
$(LIB)(cndudt.o) \
$(LIB)(cobd11.o) \
$(LIB)(cobdc1.o) \
$(LIB)(cobdc2.o) \
$(LIB)(cobdcl.o) \
$(LIB)(cobmix.o) \
$(LIB)(coclrl.o) \
$(LIB)(coforc.o) \
$(LIB)(coma0.o) \
$(LIB)(coma1.o) \
$(LIB)(comac2.o) \
$(LIB)(comac3.o) \
$(LIB)(comaco.o) \
$(LIB)(comage.o) \
$(LIB)(comili.o) \
$(LIB)(cond11.o) \
$(LIB)(condl1.o) \
$(LIB)(constr.o) \
$(LIB)(corno1.o) \
$(LIB)(cornoe.o) \
$(LIB)(cosmcb.o) \
$(LIB)(cotyn1.o) \
$(LIB)(cotyno.o) \
$(LIB)(crdudt.o) \
$(LIB)(csnta6.o) \
$(LIB)(csntae.o) \
$(LIB)(cteini.o) \
$(LIB)(desbsp.o) \
$(LIB)(dobeln.o) \
$(LIB)(dobiel.o) \
$(LIB)(docoeq.o) \
$(LIB)(docoet.o) \
$(LIB)(docomp.o) \
$(LIB)(doele1.o) \
$(LIB)(doele2.o) \
$(LIB)(dopr3h.o) \
$(LIB)(dopr3p.o) \
$(LIB)(dopr3q.o) \
$(LIB)(dopr3r.o) \
$(LIB)(dopr3t.o) \
$(LIB)(dostco.o) \
$(LIB)(dostoc.o) \
$(LIB)(dosts.o) \
$(LIB)(dotab2.o) \
$(LIB)(dotab3.o) \
$(LIB)(dotabd.o) \
$(LIB)(dotcod.o) \
$(LIB)(dotyel.o) \
$(LIB)(elasc2.o) \
$(LIB)(elasct.o) \
$(LIB)(energi.o) \
$(LIB)(err1.o) \
$(LIB)(erreur.o) \
$(LIB)(fabspl.o) \
$(LIB)(fbspli.o) \
$(LIB)(foinr1.o) \
$(LIB)(foinre.o) \
$(LIB)(imbc.o) \
$(LIB)(imbcdk.o) \
$(LIB)(imbnd0.o) \
$(LIB)(la02a.o) \
$(LIB)(lcvab.o) \
$(LIB)(lcvab5.o) \
$(LIB)(maifr.o) \
$(LIB)(mb01b.o) \
$(LIB)(mc11e.o) \
$(LIB)(mmatns.o) \
$(LIB)(mmatsd.o) \
$(LIB)(mmatsy.o) \
$(LIB)(modmai.o) \
$(LIB)(nbnint.o) \
$(LIB)(nd2q1d.o) \
$(LIB)(nd3q1d.o) \
$(LIB)(nd7noe.o) \
$(LIB)(nda7no.o) \
$(LIB)(ndaq1d.o) \
$(LIB)(noenop.o) \
$(LIB)(norme.o) \
$(LIB)(nortae.o) \
$(LIB)(noumai.o) \
$(LIB)(plonge.o) \
$(LIB)(projsc.o) \
$(LIB)(prosca.o) \
$(LIB)(qpsub.o) \
$(LIB)(reajus.o) \
$(LIB)(recafo.o) \
$(LIB)(recipe.o) \
$(LIB)(recobs.o) \
$(LIB)(refont.o) \
$(LIB)(remctd.o) \
$(LIB)(remctr.o) \
$(LIB)(remne1.o) \
$(LIB)(remne2.o) \
$(LIB)(remnew.o) \
$(LIB)(rempl1.o) \
$(LIB)(rempl2.o) \
$(LIB)(rempli.o) \
$(LIB)(rmne11.o) \
$(LIB)(rmne21.o) \
$(LIB)(rmnew1.o) \
$(LIB)(sacobs.o) \
$(LIB)(secan3.o) \
$(LIB)(semeld.o) \
$(LIB)(semele.o) \
$(LIB)(t1t2pl.o) \
$(LIB)(theam1.o) \
$(LIB)(theama.o) \
$(LIB)(theas1.o) \
$(LIB)(theass.o) \
$(LIB)(theini.o) \
$(LIB)(thelas.o) \
$(LIB)(thelct.o) \
$(LIB)(thene1.o) \
$(LIB)(thene2.o) \
$(LIB)(thene3.o) \
$(LIB)(thenew.o) \
$(LIB)(therc2.o) \
$(LIB)(therct.o) \
$(LIB)(therm1.o) \
$(LIB)(therm2.o) \
$(LIB)(therm3.o) \
$(LIB)(trempl.o) \
$(LIB)(tritab.o) \
$(LIB)(ve02a.o) \
$(LIB)(vf01b.o) \
$(LIB)(vmcon.o)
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

