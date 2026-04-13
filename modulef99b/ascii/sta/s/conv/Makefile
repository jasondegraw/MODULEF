# Nombre_de_fichiers_.fc : 70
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
$(LIB)(cnva3c.o) \
$(LIB)(cnva3g.o) \
$(LIB)(cnva3p.o) \
$(LIB)(cnvapc.o) \
$(LIB)(cnvapg.o) \
$(LIB)(cnvaph.o) \
$(LIB)(cnvapl.o) \
$(LIB)(cnvapn.o) \
$(LIB)(cnvapp.o) \
$(LIB)(cnvasg.o) \
$(LIB)(cnvass.o) \
$(LIB)(cnvatr.o) \
$(LIB)(cnvbs1.o) \
$(LIB)(cnvbsp.o) \
$(LIB)(cnvchc.o) \
$(LIB)(cnvchr.o) \
$(LIB)(cnvcl1.o) \
$(LIB)(cnvco1.o) \
$(LIB)(cnvcob.o) \
$(LIB)(cnvcol.o) \
$(LIB)(cnvcom.o) \
$(LIB)(cnvcrl.o) \
$(LIB)(cnvcro.o) \
$(LIB)(cnvdgc.o) \
$(LIB)(cnvela.o) \
$(LIB)(cnveln.o) \
$(LIB)(cnvevg.o) \
$(LIB)(cnvevm.o) \
$(LIB)(cnvfmi.o) \
$(LIB)(cnvfro.o) \
$(LIB)(cnvgac.o) \
$(LIB)(cnvgra.o) \
$(LIB)(cnvinv.o) \
$(LIB)(cnvlig.o) \
$(LIB)(cnvma2.o) \
$(LIB)(cnvma4.o) \
$(LIB)(cnvnsk.o) \
$(LIB)(cnvoib.o) \
$(LIB)(cnvoic.o) \
$(LIB)(cnvoim.o) \
$(LIB)(cnvoin.o) \
$(LIB)(cnvoit.o) \
$(LIB)(cnvpoi.o) \
$(LIB)(cnvsdb.o) \
$(LIB)(cnvtct.o) \
$(LIB)(cnvtes.o) \
$(LIB)(cnvthe.o) \
$(LIB)(cnvthv.o) \
$(LIB)(cnvtne.o) \
$(LIB)(cnvtra.o) \
$(LIB)(cnvval.o) \
$(LIB)(cobdin.o) \
$(LIB)(cosdin.o) \
$(LIB)(defmen.o) \
$(LIB)(ecrfic.o) \
$(LIB)(elnlin.o) \
$(LIB)(funcin.o) \
$(LIB)(immen3.o) \
$(LIB)(immenu.o) \
$(LIB)(immenv.o) \
$(LIB)(impgen.o) \
$(LIB)(impiso.o) \
$(LIB)(ligcou.o) \
$(LIB)(lirfic.o) \
$(LIB)(litab.o) \
$(LIB)(normin.o) \
$(LIB)(qualiw.o) \
$(LIB)(savdat.o) \
$(LIB)(tn2din.o) \
$(LIB)(valiso.o)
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

