# Nombre_de_fichiers_.fc : 220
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
$(LIB)(a2hrd.o) \
$(LIB)(abd.o) \
$(LIB)(amat.o) \
$(LIB)(b2hrd.o) \
$(LIB)(biffi.o) \
$(LIB)(bmat.o) \
$(LIB)(bt2hrd.o) \
$(LIB)(bta.o) \
$(LIB)(btabdp.o) \
$(LIB)(cadaga.o) \
$(LIB)(cadaij.o) \
$(LIB)(cadgeo.o) \
$(LIB)(cadkij.o) \
$(LIB)(cadlam.o) \
$(LIB)(calcfb.o) \
$(LIB)(caldla.o) \
$(LIB)(calgec.o) \
$(LIB)(calgeo.o) \
$(LIB)(cdaijc.o) \
$(LIB)(cdbijc.o) \
$(LIB)(cdlamc.o) \
$(LIB)(coefbc.o) \
$(LIB)(compor.o) \
$(LIB)(contra.o) \
$(LIB)(ddx.o) \
$(LIB)(derive.o) \
$(LIB)(derx.o) \
$(LIB)(dery.o) \
$(LIB)(dinteg.o) \
$(LIB)(dinvec.o) \
$(LIB)(dllsq.o) \
$(LIB)(dpenh1.o) \
$(LIB)(dpenh2.o) \
$(LIB)(ec2hrd.o) \
$(LIB)(ec3qad.o) \
$(LIB)(ecacqf.o) \
$(LIB)(ecacqh.o) \
$(LIB)(ecarga.o) \
$(LIB)(ecargc.o) \
$(LIB)(ecargp.o) \
$(LIB)(ecclot.o) \
$(LIB)(eccltr.o) \
$(LIB)(eccph1.o) \
$(LIB)(eccphx.o) \
$(LIB)(eccqfa.o) \
$(LIB)(ecdktc.o) \
$(LIB)(ecdktp.o) \
$(LIB)(ech31d.o) \
$(LIB)(echerr.o) \
$(LIB)(echhj1.o) \
$(LIB)(echlcr.o) \
$(LIB)(ecmorp.o) \
$(LIB)(ecq13d.o) \
$(LIB)(ecq15d.o) \
$(LIB)(ecq23c.o) \
$(LIB)(ecq23d.o) \
$(LIB)(ecq23x.o) \
$(LIB)(ecq25c.o) \
$(LIB)(ecq25d.o) \
$(LIB)(ecq25x.o) \
$(LIB)(ed2hrd.o) \
$(LIB)(ed3qad.o) \
$(LIB)(ed3rac.o) \
$(LIB)(ed3rad.o) \
$(LIB)(edacqf.o) \
$(LIB)(edacqh.o) \
$(LIB)(edarga.o) \
$(LIB)(edargc.o) \
$(LIB)(edargp.o) \
$(LIB)(edclot.o) \
$(LIB)(edcltr.o) \
$(LIB)(edcph1.o) \
$(LIB)(edcqfa.o) \
$(LIB)(eddktc.o) \
$(LIB)(eddktp.o) \
$(LIB)(edh31d.o) \
$(LIB)(edherr.o) \
$(LIB)(edhhj1.o) \
$(LIB)(edhlcr.o) \
$(LIB)(edmorp.o) \
$(LIB)(edp6hi.o) \
$(LIB)(edq13d.o) \
$(LIB)(edq15d.o) \
$(LIB)(edq23c.o) \
$(LIB)(edq23d.o) \
$(LIB)(edq25c.o) \
$(LIB)(edq25d.o) \
$(LIB)(efhmt.o) \
$(LIB)(efvi.o) \
$(LIB)(elaplh.o) \
$(LIB)(elaq1h.o) \
$(LIB)(elemen.o) \
$(LIB)(elk.o) \
$(LIB)(emacqh.o) \
$(LIB)(emarga.o) \
$(LIB)(emargc.o) \
$(LIB)(emargp.o) \
$(LIB)(emclot.o) \
$(LIB)(emcltr.o) \
$(LIB)(emdktp.o) \
$(LIB)(emherr.o) \
$(LIB)(emhhj1.o) \
$(LIB)(emmorp.o) \
$(LIB)(emq13d.o) \
$(LIB)(emq15d.o) \
$(LIB)(emq23c.o) \
$(LIB)(emq23d.o) \
$(LIB)(emq23x.o) \
$(LIB)(emq25c.o) \
$(LIB)(emq25d.o) \
$(LIB)(emq25x.o) \
$(LIB)(epcntr.o) \
$(LIB)(epmass.o) \
$(LIB)(epraid.o) \
$(LIB)(epsecm.o) \
$(LIB)(er2hrd.o) \
$(LIB)(er3qad.o) \
$(LIB)(er3rac.o) \
$(LIB)(eracqf.o) \
$(LIB)(eracqh.o) \
$(LIB)(erarga.o) \
$(LIB)(erargc.o) \
$(LIB)(erargp.o) \
$(LIB)(erclot.o) \
$(LIB)(ercltr.o) \
$(LIB)(ercph1.o) \
$(LIB)(ercphx.o) \
$(LIB)(ercqfa.o) \
$(LIB)(erdktc.o) \
$(LIB)(erdktp.o) \
$(LIB)(erh31d.o) \
$(LIB)(erherr.o) \
$(LIB)(erhhj1.o) \
$(LIB)(erhlcr.o) \
$(LIB)(ermorp.o) \
$(LIB)(erp6hi.o) \
$(LIB)(erq13d.o) \
$(LIB)(erq15d.o) \
$(LIB)(erq23c.o) \
$(LIB)(erq23d.o) \
$(LIB)(erq23x.o) \
$(LIB)(erq25c.o) \
$(LIB)(erq25d.o) \
$(LIB)(erq25x.o) \
$(LIB)(es2hrd.o) \
$(LIB)(es3qad.o) \
$(LIB)(es3rac.o) \
$(LIB)(esacqf.o) \
$(LIB)(esacqh.o) \
$(LIB)(esarga.o) \
$(LIB)(esargc.o) \
$(LIB)(esargp.o) \
$(LIB)(esclot.o) \
$(LIB)(escltr.o) \
$(LIB)(escph1.o) \
$(LIB)(escphx.o) \
$(LIB)(escqfa.o) \
$(LIB)(esdktc.o) \
$(LIB)(esdktp.o) \
$(LIB)(esh31d.o) \
$(LIB)(esherr.o) \
$(LIB)(eshhj1.o) \
$(LIB)(eshlcr.o) \
$(LIB)(esmorp.o) \
$(LIB)(esp6hi.o) \
$(LIB)(esq13d.o) \
$(LIB)(esq15d.o) \
$(LIB)(esq23c.o) \
$(LIB)(esq23d.o) \
$(LIB)(esq23x.o) \
$(LIB)(esq25c.o) \
$(LIB)(esq25d.o) \
$(LIB)(esq25x.o) \
$(LIB)(fbase.o) \
$(LIB)(fdb.o) \
$(LIB)(fdb1.o) \
$(LIB)(inte12.o) \
$(LIB)(inte16.o) \
$(LIB)(inte2.o) \
$(LIB)(inte6.o) \
$(LIB)(integ.o) \
$(LIB)(integ2.o) \
$(LIB)(integ3.o) \
$(LIB)(integ6.o) \
$(LIB)(intepo.o) \
$(LIB)(intepp.o) \
$(LIB)(interp.o) \
$(LIB)(intfi.o) \
$(LIB)(invec.o) \
$(LIB)(locale.o) \
$(LIB)(mamixt.o) \
$(LIB)(mass.o) \
$(LIB)(mbmixt.o) \
$(LIB)(mmass.o) \
$(LIB)(mrigid.o) \
$(LIB)(mult.o) \
$(LIB)(p0pref.o) \
$(LIB)(permc.o) \
$(LIB)(permr.o) \
$(LIB)(prefx.o) \
$(LIB)(ptint.o) \
$(LIB)(punt.o) \
$(LIB)(quad.o) \
$(LIB)(raidlo.o) \
$(LIB)(rigid.o) \
$(LIB)(riordr.o) \
$(LIB)(rp6hi.o) \
$(LIB)(scrica.o) \
$(LIB)(scricb.o) \
$(LIB)(scrico.o) \
$(LIB)(sms.o) \
$(LIB)(sp6hi.o) \
$(LIB)(taclo.o) \
$(LIB)(tern.o) \
$(LIB)(ternot.o) \
$(LIB)(tncltr.o) \
$(LIB)(transe.o) \
$(LIB)(valeur.o) \
$(LIB)(valint.o) \
$(LIB)(vecvec.o)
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

