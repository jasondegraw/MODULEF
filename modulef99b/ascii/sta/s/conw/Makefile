# Nombre_de_fichiers_.fc : 115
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
$(LIB)(adpnow.o) \
$(LIB)(affnow.o) \
$(LIB)(aidew.o) \
$(LIB)(aigunw.o) \
$(LIB)(apno3w.o) \
$(LIB)(apnop3.o) \
$(LIB)(apnopw.o) \
$(LIB)(assatw.o) \
$(LIB)(assemw.o) \
$(LIB)(assgcw.o) \
$(LIB)(bdisew.o) \
$(LIB)(bspliw.o) \
$(LIB)(charpw.o) \
$(LIB)(chol1w.o) \
$(LIB)(chol2w.o) \
$(LIB)(cholpw.o) \
$(LIB)(chor1w.o) \
$(LIB)(chorpw.o) \
$(LIB)(cnvap3.o) \
$(LIB)(cobdcw.o) \
$(LIB)(cobvvw.o) \
$(LIB)(codevw.o) \
$(LIB)(cofomw.o) \
$(LIB)(colibw.o) \
$(LIB)(comacw.o) \
$(LIB)(comprw.o) \
$(LIB)(cornow.o) \
$(LIB)(cosdbw.o) \
$(LIB)(cotabw.o) \
$(LIB)(coup3w.o) \
$(LIB)(croupw.o) \
$(LIB)(csntaw.o) \
$(LIB)(ctytaw.o) \
$(LIB)(deff2w.o) \
$(LIB)(deffow.o) \
$(LIB)(definw.o) \
$(LIB)(defnow.o) \
$(LIB)(dgradw.o) \
$(LIB)(dtri3w.o) \
$(LIB)(elaplw.o) \
$(LIB)(elimnw.o) \
$(LIB)(elnlcw.o) \
$(LIB)(evo2pw.o) \
$(LIB)(evolgw.o) \
$(LIB)(exresw.o) \
$(LIB)(extaew.o) \
$(LIB)(fluxtw.o) \
$(LIB)(foinrw.o) \
$(LIB)(frontw.o) \
$(LIB)(gauspw.o) \
$(LIB)(geodew.o) \
$(LIB)(geonow.o) \
$(LIB)(gibbsw.o) \
$(LIB)(gradiw.o) \
$(LIB)(gyptiw.o) \
$(LIB)(hookew.o) \
$(LIB)(imagew.o) \
$(LIB)(imbcqw.o) \
$(LIB)(imnopw.o) \
$(LIB)(impobw.o) \
$(LIB)(impovw.o) \
$(LIB)(infosw.o) \
$(LIB)(interw.o) \
$(LIB)(inverw.o) \
$(LIB)(isopiw.o) \
$(LIB)(ma23dw.o) \
$(LIB)(ma2d3w.o) \
$(LIB)(maxdlw.o) \
$(LIB)(modmaw.o) \
$(LIB)(modn1w.o) \
$(LIB)(modnow.o) \
$(LIB)(noforw.o) \
$(LIB)(nopgew.o) \
$(LIB)(normew.o) \
$(LIB)(nskinw.o) \
$(LIB)(nummiw.o) \
$(LIB)(prsdow.o) \
$(LIB)(recolw.o) \
$(LIB)(refcow.o) \
$(LIB)(referw.o) \
$(LIB)(refnow.o) \
$(LIB)(refpow.o) \
$(LIB)(rehp1w.o) \
$(LIB)(remtew.o) \
$(LIB)(retriw.o) \
$(LIB)(rotapw.o) \
$(LIB)(sdovdw.o) \
$(LIB)(sdovrw.o) \
$(LIB)(stresw.o) \
$(LIB)(syfxew.o) \
$(LIB)(symatw.o) \
$(LIB)(symbnw.o) \
$(LIB)(syprew.o) \
$(LIB)(sypslw.o) \
$(LIB)(syresw.o) \
$(LIB)(teneaw.o) \
$(LIB)(testsw.o) \
$(LIB)(thelaw.o) \
$(LIB)(thelcw.o) \
$(LIB)(thelvw.o) \
$(LIB)(tn2d3w.o) \
$(LIB)(toutw.o) \
$(LIB)(tracow.o) \
$(LIB)(transw.o) \
$(LIB)(trcoaw.o) \
$(LIB)(trmacw.o) \
$(LIB)(trmc3w.o) \
$(LIB)(trnopw.o) \
$(LIB)(trpoiw.o) \
$(LIB)(trprow.o) \
$(LIB)(trstrw.o) \
$(LIB)(unionw.o) \
$(LIB)(valprw.o) \
$(LIB)(vis3dw.o) \
$(LIB)(wrnopw.o)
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

