# Nombre_de_fichiers_.fc : 72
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
$(LIB)(addarb.o) \
$(LIB)(addmen.o) \
$(LIB)(affmen.o) \
$(LIB)(affoff.o) \
$(LIB)(affonn.o) \
$(LIB)(allcod.o) \
$(LIB)(allicd.o) \
$(LIB)(alloff.o) \
$(LIB)(annarb.o) \
$(LIB)(bipint.o) \
$(LIB)(cadrtx.o) \
$(LIB)(chamen.o) \
$(LIB)(codact.o) \
$(LIB)(codbas.o) \
$(LIB)(codinq.o) \
$(LIB)(codpas.o) \
$(LIB)(crret.o) \
$(LIB)(dactiv.o) \
$(LIB)(deffen.o) \
$(LIB)(defmfg.o) \
$(LIB)(delmen.o) \
$(LIB)(dfmgra.o) \
$(LIB)(efffeg.o) \
$(LIB)(efffen.o) \
$(LIB)(etecod.o) \
$(LIB)(eteicd.o) \
$(LIB)(fentxg.o) \
$(LIB)(fentxt.o) \
$(LIB)(fndcod.o) \
$(LIB)(fndicd.o) \
$(LIB)(getabs.o) \
$(LIB)(getmen.o) \
$(LIB)(icdact.o) \
$(LIB)(icdbas.o) \
$(LIB)(icdinq.o) \
$(LIB)(icdpas.o) \
$(LIB)(impinv.o) \
$(LIB)(impoff.o) \
$(LIB)(imponn.o) \
$(LIB)(iniarb.o) \
$(LIB)(iniint.o) \
$(LIB)(inimsq.o) \
$(LIB)(initxg.o) \
$(LIB)(initxt.o) \
$(LIB)(inpint.o) \
$(LIB)(inprsp.o) \
$(LIB)(inptxt.o) \
$(LIB)(inqarb.o) \
$(LIB)(inqfen.o) \
$(LIB)(inqite.o) \
$(LIB)(invcod.o) \
$(LIB)(invicd.o) \
$(LIB)(isamen.o) \
$(LIB)(iteini.o) \
$(LIB)(locate.o) \
$(LIB)(memory.o) \
$(LIB)(menfen.o) \
$(LIB)(nbrite.o) \
$(LIB)(nivoar.o) \
$(LIB)(numcod.o) \
$(LIB)(numicd.o) \
$(LIB)(numite.o) \
$(LIB)(prtext.o) \
$(LIB)(qelfen.o) \
$(LIB)(ractiv.o) \
$(LIB)(rmvmen.o) \
$(LIB)(seeite.o) \
$(LIB)(subarb.o) \
$(LIB)(submen.o) \
$(LIB)(tractx.o) \
$(LIB)(wchcod.o) \
$(LIB)(wchicd.o)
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

getmen.f:../include/key_board.ins 
	touch $@
