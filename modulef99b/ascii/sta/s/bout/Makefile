# Nombre_de_fichiers_.fc : 96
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
$(LIB)(actmn.o) \
$(LIB)(addrvb.o) \
$(LIB)(afbut.o) \
$(LIB)(afcadr.o) \
$(LIB)(afcomm.o) \
$(LIB)(afcur.o) \
$(LIB)(afecra.o) \
$(LIB)(affmn.o) \
$(LIB)(afftxt.o) \
$(LIB)(afintx.o) \
$(LIB)(afoutx.o) \
$(LIB)(bactiv.o) \
$(LIB)(bonoff.o) \
$(LIB)(bs1.o) \
$(LIB)(butaff.o) \
$(LIB)(clearf.o) \
$(LIB)(clrbut.o) \
$(LIB)(colbut.o) \
$(LIB)(coltab.o) \
$(LIB)(ctrcur.o) \
$(LIB)(dactmn.o) \
$(LIB)(dowtxt.o) \
$(LIB)(drintx.o) \
$(LIB)(drwbut.o) \
$(LIB)(drwrec.o) \
$(LIB)(editxt.o) \
$(LIB)(eteifn.o) \
$(LIB)(eteimn.o) \
$(LIB)(fenmn.o) \
$(LIB)(getcur.o) \
$(LIB)(getnul.o) \
$(LIB)(inibut.o) \
$(LIB)(inintx.o) \
$(LIB)(initmn.o) \
$(LIB)(inqamn.o) \
$(LIB)(inqbut.o) \
$(LIB)(inqfmn.o) \
$(LIB)(inqfn.o) \
$(LIB)(inqmn.o) \
$(LIB)(inqstk.o) \
$(LIB)(inqszt.o) \
$(LIB)(inqxbt.o) \
$(LIB)(instxt.o) \
$(LIB)(iqmxbt.o) \
$(LIB)(itrprt.o) \
$(LIB)(lgacti.o) \
$(LIB)(lganal.o) \
$(LIB)(lgenac.o) \
$(LIB)(lgenco.o) \
$(LIB)(lgexec.o) \
$(LIB)(lgfind.o) \
$(LIB)(lgqnu.o) \
$(LIB)(lgqnux.o) \
$(LIB)(lgscan.o) \
$(LIB)(lirbut.o) \
$(LIB)(lirmn.o) \
$(LIB)(marqtx.o) \
$(LIB)(mdfcol.o) \
$(LIB)(modulf.o) \
$(LIB)(movefn.o) \
$(LIB)(needle.o) \
$(LIB)(outxx.o) \
$(LIB)(popfn.o) \
$(LIB)(prbut.o) \
$(LIB)(prcadr.o) \
$(LIB)(prcomm.o) \
$(LIB)(prcur.o) \
$(LIB)(precra.o) \
$(LIB)(printx.o) \
$(LIB)(printy.o) \
$(LIB)(proutx.o) \
$(LIB)(prpbut.o) \
$(LIB)(prpmn.o) \
$(LIB)(prsztx.o) \
$(LIB)(ptccod.o) \
$(LIB)(pticod.o) \
$(LIB)(pullmn.o) \
$(LIB)(pushmn.o) \
$(LIB)(razout.o) \
$(LIB)(rcurs.o) \
$(LIB)(rintxt.o) \
$(LIB)(scan99.o) \
$(LIB)(scnbut.o) \
$(LIB)(setbut.o) \
$(LIB)(setcbt.o) \
$(LIB)(setcur.o) \
$(LIB)(setitm.o) \
$(LIB)(setszt.o) \
$(LIB)(strbut.o) \
$(LIB)(tttbut.o) \
$(LIB)(txtbut.o) \
$(LIB)(updcol.o) \
$(LIB)(updcur.o) \
$(LIB)(uptxt.o) \
$(LIB)(valcur.o) \
$(LIB)(wrtxxx.o)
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

actmn.f:../include/menus.ins 
	touch $@
addrvb.f:../include/boutons.ins 
	touch $@
afbut.f:../include/boutons.ins 
	touch $@
afcadr.f:../include/boutons.ins 
	touch $@
afcomm.f:../include/boutons.ins 
	touch $@
afcur.f:../include/boutons.ins 
	touch $@
afecra.f:../include/boutons.ins 
	touch $@
affmn.f:../include/menus.ins 
	touch $@
afftxt.f:../include/boutons.ins 
	touch $@
afintx.f:../include/boutons.ins 
	touch $@
afoutx.f:../include/boutons.ins 
	touch $@
bactiv.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
bonoff.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
butaff.f:../include/boutons.ins 
	touch $@
clearf.f:../include/boutons.ins 
	touch $@
clrbut.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
colbut.f:../include/boutons.ins 
	touch $@
coltab.f:../include/boutons.ins 
	touch $@
ctrcur.f:../include/type_but.ins 
	touch $@
dactmn.f:../include/menus.ins 
	touch $@
dowtxt.f:../include/boutons.ins 
	touch $@
drintx.f:../include/boutons.ins 
	touch $@
drwbut.f:../include/boutons.ins 
	touch $@
drwrec.f:../include/boutons.ins 
	touch $@
editxt.f:../include/boutons.ins ../include/key_board.ins 
	touch $@
eteifn.f:../include/menus.ins 
	touch $@
eteimn.f:../include/menus.ins 
	touch $@
fenmn.f:../include/menus.ins 
	touch $@
getcur.f:../include/boutons.ins 
	touch $@
getnul.f:../include/boutons.ins 
	touch $@
inibut.f:../include/boutons.ins 
	touch $@
inintx.f:../include/boutons.ins 
	touch $@
initmn.f:../include/menus.ins 
	touch $@
inqamn.f:../include/menus.ins 
	touch $@
inqbut.f:../include/boutons.ins 
	touch $@
inqfmn.f:../include/menus.ins 
	touch $@
inqfn.f:../include/menus.ins 
	touch $@
inqmn.f:../include/menus.ins 
	touch $@
inqstk.f:../include/menus.ins 
	touch $@
inqszt.f:../include/boutons.ins 
	touch $@
inqxbt.f:../include/boutons.ins 
	touch $@
instxt.f:../include/boutons.ins 
	touch $@
iqmxbt.f:../include/boutons.ins 
	touch $@
itrprt.f:../include/boutons.ins 
	touch $@
lganal.f:../include/actqnuexp.ins ../include/lgbouts_datas.ins ../include/lgparam.ins 
	touch $@
lgscan.f:../include/lgbouts_mots_cles.ins ../include/lgparam.ins 
	touch $@
lirbut.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
lirmn.f:../include/menus.ins 
	touch $@
marqtx.f:../include/boutons.ins 
	touch $@
mdfcol.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
modulf.f:../include/boutons.ins 
	touch $@
movefn.f:../include/menus.ins 
	touch $@
needle.f:../include/boutons.ins 
	touch $@
outxx.f:../include/boutons.ins ../include/key_board.ins 
	touch $@
popfn.f:../include/menus.ins 
	touch $@
prbut.f:../include/boutons.ins 
	touch $@
prcadr.f:../include/boutons.ins 
	touch $@
prcomm.f:../include/boutons.ins 
	touch $@
prcur.f:../include/boutons.ins 
	touch $@
precra.f:../include/boutons.ins 
	touch $@
printx.f:../include/boutons.ins 
	touch $@
proutx.f:../include/boutons.ins 
	touch $@
prpbut.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
prpmn.f:../include/menus.ins 
	touch $@
prsztx.f:../include/boutons.ins 
	touch $@
ptccod.f:../include/boutons.ins 
	touch $@
pticod.f:../include/boutons.ins 
	touch $@
pullmn.f:../include/menus.ins 
	touch $@
pushmn.f:../include/menus.ins 
	touch $@
razout.f:../include/boutons.ins 
	touch $@
rcurs.f:../include/boutons.ins 
	touch $@
rintxt.f:../include/boutons.ins 
	touch $@
scnbut.f:../include/boutons.ins ../include/key_board.ins 
	touch $@
setbut.f:../include/boutons.ins 
	touch $@
setcbt.f:../include/boutons.ins 
	touch $@
setcur.f:../include/boutons.ins 
	touch $@
setitm.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
setszt.f:../include/boutons.ins 
	touch $@
strbut.f:../include/boutons.ins 
	touch $@
txtbut.f:../include/boutons.ins 
	touch $@
updcol.f:../include/boutons.ins ../include/external_boutons.ins 
	touch $@
updcur.f:../include/boutons.ins 
	touch $@
uptxt.f:../include/boutons.ins 
	touch $@
valcur.f:../include/boutons.ins 
	touch $@
