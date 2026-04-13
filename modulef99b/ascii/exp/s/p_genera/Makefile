# Nombre_de_fichiers_.fc : 27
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
$(LIB)(debug.o) \
$(LIB)(gdebug.o) \
$(LIB)(getunf.o) \
$(LIB)(itrct0.o) \
$(LIB)(itrctx.o) \
$(LIB)(perif0.o) \
$(LIB)(perifx.o) \
$(LIB)(rchars.o) \
$(LIB)(rdble.o) \
$(LIB)(rintg.o) \
$(LIB)(rreal.o) \
$(LIB)(wchari.o) \
$(LIB)(wchars.o) \
$(LIB)(zcentr.o) \
$(LIB)(zcolor.o) \
$(LIB)(zfndtc.o) \
$(LIB)(zgnum.o) \
$(LIB)(zgrey.o) \
$(LIB)(zgtext.o) \
$(LIB)(zivcol.o) \
$(LIB)(zivhsl.o) \
$(LIB)(zivrvb.o) \
$(LIB)(zlintm.o) \
$(LIB)(zseg2.o) \
$(LIB)(zsftxt.o) \
$(LIB)(zstrok.o) \
$(LIB)(ztxt.o)
	cd $(CompileDir);$(AR) $(ARFLAGS) $@ *.o
	rm -r -f  $(CompileDir)
	if [ -n "$(RANLIB)" ] ;  then cd /tmp ; $(RANLIB) $@; fi; exit 0
	@echo $@ is up to date

$(CompileDir): FORCE
	@if [ -d $@ ] ; then  cd $@;$(AR) $(ARFLAGS) $(LIB) *.o;rm -f  *;\
        else mkdir $@;fi; \
        cd $@ ; ln -s $(MR)/ascii/$(MV)/s/include/* . ;\
        exit 0
FORCE:

.o.a:;

zgnum.f:../include/key_board.ins 
	touch $@
zgtext.f:../include/key_board.ins 
	touch $@
zstrok.f:../include/key_board.ins 
	touch $@
