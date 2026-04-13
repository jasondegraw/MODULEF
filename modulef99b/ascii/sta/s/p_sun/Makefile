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
$(LIB)(core_colmap.o) \
$(LIB)(core_draw.o) \
$(LIB)(core_error.o) \
$(LIB)(core_getxyc.o) \
$(LIB)(core_init.o) \
$(LIB)(core_term.o) \
$(LIB)(itrct20.o) \
$(LIB)(itrct6.o) \
$(LIB)(perif20.o) \
$(LIB)(perif6.o)
	cd $(CompileDir);$(AR) $(ARFLAGS) $@ *.o
	rm -r -f  $(CompileDir)
	if [ -n "$(RANLIB)" ] ;  then cd /tmp ; $(RANLIB) $@; fi; exit 0
	@echo $@ is up to date
$(CompileDir): FORCE
	@if [ -d $@ ] ; then  cd $@;$(AR) $(ARFLAGS) $(LIB) *.o;rm -f  *;\
        else mkdir $@;fi;exit 0
FORCE:

itrct20.c:../include/f2c.h
	touch $@
perif20.c:../include/f2c.h
	touch $@
itrct20.c:../include/key_board.h
	touch $@
