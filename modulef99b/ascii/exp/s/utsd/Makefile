# Nombre_de_fichiers_.fc : 169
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
$(LIB)(aelesu.o) \
$(LIB)(ajass.o) \
$(LIB)(apfro.o) \
$(LIB)(bdiseq.o) \
$(LIB)(calcoe.o) \
$(LIB)(calfin.o) \
$(LIB)(charb4.o) \
$(LIB)(charvi.o) \
$(LIB)(clcnsf.o) \
$(LIB)(clmai5.o) \
$(LIB)(clmaia.o) \
$(LIB)(clmail.o) \
$(LIB)(clno5c.o) \
$(LIB)(clnoia.o) \
$(LIB)(clnoin.o) \
$(LIB)(clnop5.o) \
$(LIB)(clnopo.o) \
$(LIB)(cmua5d.o) \
$(LIB)(cmua5n.o) \
$(LIB)(cmua5s.o) \
$(LIB)(cndln.o) \
$(LIB)(coar3d.o) \
$(LIB)(coarbr.o) \
$(LIB)(cobvvp.o) \
$(LIB)(codeva.o) \
$(LIB)(coelf1.o) \
$(LIB)(coelfa.o) \
$(LIB)(cogeo1.o) \
$(LIB)(cogeo2.o) \
$(LIB)(compre.o) \
$(LIB)(comprm.o) \
$(LIB)(comtae.o) \
$(LIB)(concat.o) \
$(LIB)(copisd.o) \
$(LIB)(corea1.o) \
$(LIB)(coreas.o) \
$(LIB)(cosdb.o) \
$(LIB)(cosnob.o) \
$(LIB)(cotasd.o) \
$(LIB)(ctyta1.o) \
$(LIB)(ctytae.o) \
$(LIB)(ctyvvp.o) \
$(LIB)(domail.o) \
$(LIB)(ecflib.o) \
$(LIB)(ecria1.o) \
$(LIB)(ecrtae.o) \
$(LIB)(ectafo.o) \
$(LIB)(ectasd.o) \
$(LIB)(elvois.o) \
$(LIB)(estasf.o) \
$(LIB)(esvvpr.o) \
$(LIB)(findel.o) \
$(LIB)(findia.o) \
$(LIB)(genoel.o) \
$(LIB)(geonop.o) \
$(LIB)(iaij1.o) \
$(LIB)(im1bdc.o) \
$(LIB)(imama1.o) \
$(LIB)(imama2.o) \
$(LIB)(imamat.o) \
$(LIB)(imatr1.o) \
$(LIB)(imatri.o) \
$(LIB)(imb.o) \
$(LIB)(imb1.o) \
$(LIB)(imb23.o) \
$(LIB)(imbdcl.o) \
$(LIB)(imcoo1.o) \
$(LIB)(imcoo2.o) \
$(LIB)(imcoor.o) \
$(LIB)(imforc.o) \
$(LIB)(imgeo2.o) \
$(LIB)(imgeom.o) \
$(LIB)(imhyma.o) \
$(LIB)(immai2.o) \
$(LIB)(immai3.o) \
$(LIB)(immai5.o) \
$(LIB)(immail.o) \
$(LIB)(immili.o) \
$(LIB)(immplr.o) \
$(LIB)(immua.o) \
$(LIB)(imnop2.o) \
$(LIB)(imnop5.o) \
$(LIB)(imnopo.o) \
$(LIB)(imnops.o) \
$(LIB)(imprec.o) \
$(LIB)(imta01.o) \
$(LIB)(imtade.o) \
$(LIB)(imtae.o) \
$(LIB)(imtail.o) \
$(LIB)(imtasd.o) \
$(LIB)(imtyno.o) \
$(LIB)(imvvpr.o) \
$(LIB)(infobb.o) \
$(LIB)(infoco.o) \
$(LIB)(infoge.o) \
$(LIB)(infoma.o) \
$(LIB)(infota.o) \
$(LIB)(inicsd.o) \
$(LIB)(initmp.o) \
$(LIB)(intab0.o) \
$(LIB)(inter2.o) \
$(LIB)(inter3.o) \
$(LIB)(intndl.o) \
$(LIB)(ismail.o) \
$(LIB)(isnop5.o) \
$(LIB)(lecfic.o) \
$(LIB)(letafo.o) \
$(LIB)(letasd.o) \
$(LIB)(lrndl1.o) \
$(LIB)(lsvvpr.o) \
$(LIB)(maxdlb.o) \
$(LIB)(ncmuns.o) \
$(LIB)(ndl.o) \
$(LIB)(ndl0.o) \
$(LIB)(nivlib.o) \
$(LIB)(noeuds.o) \
$(LIB)(nofosd.o) \
$(LIB)(nop2p1.o) \
$(LIB)(nopgeo.o) \
$(LIB)(noq2q1.o) \
$(LIB)(notrp1.o) \
$(LIB)(nponof.o) \
$(LIB)(nupag.o) \
$(LIB)(nupage.o) \
$(LIB)(prin1b.o) \
$(LIB)(printb.o) \
$(LIB)(racrno.o) \
$(LIB)(resour.o) \
$(LIB)(retasd.o) \
$(LIB)(saucsd.o) \
$(LIB)(sautp.o) \
$(LIB)(sdconv.o) \
$(LIB)(sddesc.o) \
$(LIB)(sdecfo.o) \
$(LIB)(sdecri.o) \
$(LIB)(sdlec2.o) \
$(LIB)(sdlect.o) \
$(LIB)(sdlifo.o) \
$(LIB)(sdrech.o) \
$(LIB)(sdrefo.o) \
$(LIB)(sdrest.o) \
$(LIB)(sdsafo.o) \
$(LIB)(sdsauv.o) \
$(LIB)(sdtbdc.o) \
$(LIB)(sdttae.o) \
$(LIB)(stamd.o) \
$(LIB)(stamr.o) \
$(LIB)(symbel.o) \
$(LIB)(tablsd.o) \
$(LIB)(tam.o) \
$(LIB)(tammua.o) \
$(LIB)(tav1.o) \
$(LIB)(tav2.o) \
$(LIB)(tavel2.o) \
$(LIB)(tavoi1.o) \
$(LIB)(tavoi2.o) \
$(LIB)(tavoi3.o) \
$(LIB)(tavois.o) \
$(LIB)(tramad.o) \
$(LIB)(tramar.o) \
$(LIB)(transb.o) \
$(LIB)(trp2p1.o) \
$(LIB)(trq2q1.o) \
$(LIB)(trtrp1.o) \
$(LIB)(tuersd.o) \
$(LIB)(tutasd.o) \
$(LIB)(unionb.o) \
$(LIB)(vvprdr.o) \
$(LIB)(wrnopo.o)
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

