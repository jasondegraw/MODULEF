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
$(LIB): $(CompileDir) \
$(LIB)(_XtInherit.o) \
$(LIB)(bip.o) \
$(LIB)(dinfo.o) \
$(LIB)(exec.o) \
$(LIB)(getenvc.o) \
$(LIB)(getenvs.o) \
$(LIB)(iand.o) \
$(LIB)(ieor.o) \
$(LIB)(iinfo.o) \
$(LIB)(ior.o) \
$(LIB)(kinfo.o) \
$(LIB)(majusc.o) \
$(LIB)(minusc.o) \
$(LIB)(nomfsd.o) \
$(LIB)(ouvrir.o) \
$(LIB)(retpag.o) \
$(LIB)(rinfo.o) \
$(LIB)(tilt.o) \
$(LIB)(trunit.o) \
$(LIB)(units.o)
	cd $(CompileDir);$(AR) $(ARFLAGS) $@ *.o
	rm -r -f  $(CompileDir)
	if [ -n "$(RANLIB)" ] ;  then cd /tmp ; $(RANLIB) $@; fi; exit 0
	@echo $@ is up to date
$(CompileDir): FORCE
	@if [ -d $@ ] ; then  cd $@;$(AR) $(ARFLAGS) $(LIB) *.o;rm -f  *;\
        else mkdir $@;fi;exit 0
FORCE:

getenvc.c:../include/f2c.h
	touch $@
