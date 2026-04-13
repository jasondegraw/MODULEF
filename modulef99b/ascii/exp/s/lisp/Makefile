# Nombre_de_fichiers_.fc : 45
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
$(LIB)(append.o) \
$(LIB)(appenx.o) \
$(LIB)(back.o) \
$(LIB)(caaaar.o) \
$(LIB)(caaadr.o) \
$(LIB)(caaar.o) \
$(LIB)(caadar.o) \
$(LIB)(caaddr.o) \
$(LIB)(caadr.o) \
$(LIB)(caar.o) \
$(LIB)(cadaar.o) \
$(LIB)(cadadr.o) \
$(LIB)(cadar.o) \
$(LIB)(caddar.o) \
$(LIB)(cadddr.o) \
$(LIB)(caddr.o) \
$(LIB)(cadr.o) \
$(LIB)(cdaaar.o) \
$(LIB)(cdaadr.o) \
$(LIB)(cdaar.o) \
$(LIB)(cdadar.o) \
$(LIB)(cdaddr.o) \
$(LIB)(cdadr.o) \
$(LIB)(cdar.o) \
$(LIB)(cddaar.o) \
$(LIB)(cddadr.o) \
$(LIB)(cddar.o) \
$(LIB)(cdddar.o) \
$(LIB)(cddddr.o) \
$(LIB)(cdddr.o) \
$(LIB)(cddr.o) \
$(LIB)(cons.o) \
$(LIB)(copy.o) \
$(LIB)(freel.o) \
$(LIB)(get.o) \
$(LIB)(inilst.o) \
$(LIB)(last.o) \
$(LIB)(length.o) \
$(LIB)(mapc.o) \
$(LIB)(mapc1.o) \
$(LIB)(member.o) \
$(LIB)(nrever.o) \
$(LIB)(removv.o) \
$(LIB)(removx.o) \
$(LIB)(revers.o)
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

append.f:../include/cmmlistes.ins 
	touch $@
appenx.f:../include/cmmlistes.ins 
	touch $@
back.f:../include/cmmlistes.ins 
	touch $@
caaaar.f:../include/cmmlistes.ins 
	touch $@
caaadr.f:../include/cmmlistes.ins 
	touch $@
caaar.f:../include/cmmlistes.ins 
	touch $@
caadar.f:../include/cmmlistes.ins 
	touch $@
caaddr.f:../include/cmmlistes.ins 
	touch $@
caadr.f:../include/cmmlistes.ins 
	touch $@
caar.f:../include/cmmlistes.ins 
	touch $@
cadaar.f:../include/cmmlistes.ins 
	touch $@
cadadr.f:../include/cmmlistes.ins 
	touch $@
cadar.f:../include/cmmlistes.ins 
	touch $@
caddar.f:../include/cmmlistes.ins 
	touch $@
cadddr.f:../include/cmmlistes.ins 
	touch $@
caddr.f:../include/cmmlistes.ins 
	touch $@
cadr.f:../include/cmmlistes.ins 
	touch $@
cdaaar.f:../include/cmmlistes.ins 
	touch $@
cdaadr.f:../include/cmmlistes.ins 
	touch $@
cdaar.f:../include/cmmlistes.ins 
	touch $@
cdadar.f:../include/cmmlistes.ins 
	touch $@
cdaddr.f:../include/cmmlistes.ins 
	touch $@
cdadr.f:../include/cmmlistes.ins 
	touch $@
cdar.f:../include/cmmlistes.ins 
	touch $@
cddaar.f:../include/cmmlistes.ins 
	touch $@
cddadr.f:../include/cmmlistes.ins 
	touch $@
cddar.f:../include/cmmlistes.ins 
	touch $@
cdddar.f:../include/cmmlistes.ins 
	touch $@
cddddr.f:../include/cmmlistes.ins 
	touch $@
cdddr.f:../include/cmmlistes.ins 
	touch $@
cddr.f:../include/cmmlistes.ins 
	touch $@
cons.f:../include/cmmlistes.ins 
	touch $@
copy.f:../include/cmmlistes.ins 
	touch $@
freel.f:../include/cmmlistes.ins 
	touch $@
get.f:../include/cmmlistes.ins 
	touch $@
inilst.f:../include/cmmlistes.ins 
	touch $@
last.f:../include/cmmlistes.ins 
	touch $@
length.f:../include/cmmlistes.ins 
	touch $@
mapc.f:../include/cmmlistes.ins 
	touch $@
mapc1.f:../include/cmmlistes.ins 
	touch $@
member.f:../include/cmmlistes.ins 
	touch $@
nrever.f:../include/cmmlistes.ins 
	touch $@
removv.f:../include/cmmlistes.ins 
	touch $@
removx.f:../include/cmmlistes.ins 
	touch $@
revers.f:../include/cmmlistes.ins 
	touch $@
