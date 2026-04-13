# Nombre_de_fichiers_.fc : 22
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
$(LIB)(genf.o) \
$(LIB)(zg.o) \
$(LIB)(zganal.o) \
$(LIB)(zgcode.o) \
$(LIB)(zgcomp.o) \
$(LIB)(zgconv.o) \
$(LIB)(zgdbug.o) \
$(LIB)(zgdcl.o) \
$(LIB)(zgfort.o) \
$(LIB)(zggen1.o) \
$(LIB)(zggen2.o) \
$(LIB)(zggen3.o) \
$(LIB)(zglist.o) \
$(LIB)(zgnumm.o) \
$(LIB)(zgpack.o) \
$(LIB)(zgpshc.o) \
$(LIB)(zgread.o) \
$(LIB)(zgrun.o) \
$(LIB)(zgscan.o) \
$(LIB)(zgtnam.o) \
$(LIB)(zgtype.o) \
$(LIB)(zgupty.o)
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

genf.f:../include/bds.ins ../include/td2d.ins 
	touch $@
zg.f:../include/zgcommon.ins 
	touch $@
zganal.f:../include/zg_datas.ins ../include/zgparam.ins 
	touch $@
zgcomp.f:../include/zgcommon.ins 
	touch $@
zgconv.f:../include/zgparam.ins 
	touch $@
zgdbug.f:../include/zgparam.ins 
	touch $@
zgdcl.f:../include/zgparam.ins 
	touch $@
zggen1.f:../include/zgparam.ins 
	touch $@
zggen2.f:../include/zgparam.ins 
	touch $@
zggen3.f:../include/zgparam.ins 
	touch $@
zglist.f:../include/zgparam.ins 
	touch $@
zgnumm.f:../include/zgcommon.ins 
	touch $@
zgpshc.f:../include/zgparam.ins 
	touch $@
zgrun.f:../include/zgcommon.ins 
	touch $@
zgscan.f:../include/zg_mots_cles.ins ../include/zgcommon.ins 
	touch $@
zgtnam.f:../include/zgparam.ins 
	touch $@
zgupty.f:../include/zgparam.ins 
	touch $@
