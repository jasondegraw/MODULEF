# Nombre_de_fichiers_.fc : 230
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
$(LIB)(acnt.o) \
$(LIB)(acursp.o) \
$(LIB)(acurxy.o) \
$(LIB)(addms1.o) \
$(LIB)(addmsh.o) \
$(LIB)(addnop.o) \
$(LIB)(addnp5.o) \
$(LIB)(addomn.o) \
$(LIB)(addray.o) \
$(LIB)(addref.o) \
$(LIB)(adjatr.o) \
$(LIB)(afcalc.o) \
$(LIB)(afetat.o) \
$(LIB)(affich.o) \
$(LIB)(afmenu.o) \
$(LIB)(aligne.o) \
$(LIB)(alloc.o) \
$(LIB)(anal0.o) \
$(LIB)(anal1.o) \
$(LIB)(anal2.o) \
$(LIB)(anal3.o) \
$(LIB)(anal5.o) \
$(LIB)(anal6.o) \
$(LIB)(appli2.o) \
$(LIB)(appli3.o) \
$(LIB)(aproch.o) \
$(LIB)(atang2.o) \
$(LIB)(atgadj.o) \
$(LIB)(bd2bd.o) \
$(LIB)(bd2bd3.o) \
$(LIB)(bd2bdg.o) \
$(LIB)(bd3bd.o) \
$(LIB)(bd3bd2.o) \
$(LIB)(bdbd2.o) \
$(LIB)(bsd1d2.o) \
$(LIB)(calcul.o) \
$(LIB)(ccctg3.o) \
$(LIB)(ccntc.o) \
$(LIB)(chtrgl.o) \
$(LIB)(clnfnt.o) \
$(LIB)(cmp2d.o) \
$(LIB)(cnqadd.o) \
$(LIB)(cnqasy.o) \
$(LIB)(cnqcc2.o) \
$(LIB)(cnqdrt.o) \
$(LIB)(cnqint.o) \
$(LIB)(cnqp.o) \
$(LIB)(cnqsu1.o) \
$(LIB)(cnqsub.o) \
$(LIB)(cnstr2.o) \
$(LIB)(cohefi.o) \
$(LIB)(coherx.o) \
$(LIB)(colorf.o) \
$(LIB)(compres.o) \
$(LIB)(connex.o) \
$(LIB)(cou1rf.o) \
$(LIB)(cprim.o) \
$(LIB)(cr8.o) \
$(LIB)(ctgccc.o) \
$(LIB)(cutpc.o) \
$(LIB)(degen.o) \
$(LIB)(demkmn.o) \
$(LIB)(design.o) \
$(LIB)(dofiss.o) \
$(LIB)(dp1d1a.o) \
$(LIB)(draw.o) \
$(LIB)(drawa.o) \
$(LIB)(drawad.o) \
$(LIB)(drawbd.o) \
$(LIB)(drawc.o) \
$(LIB)(drawd.o) \
$(LIB)(drawfl.o) \
$(LIB)(drawmk.o) \
$(LIB)(drawp.o) \
$(LIB)(drawq.o) \
$(LIB)(draws.o) \
$(LIB)(drawsp.o) \
$(LIB)(drp1p2.o) \
$(LIB)(drwmsh.o) \
$(LIB)(dtc1c2.o) \
$(LIB)(dtcodo.o) \
$(LIB)(dtdomn.o) \
$(LIB)(dtp1sp.o) \
$(LIB)(dtp1xx.o) \
$(LIB)(dumpad.o) \
$(LIB)(dumpbd.o) \
$(LIB)(ecrms1.o) \
$(LIB)(ecrmsh.o) \
$(LIB)(ecrnop.o) \
$(LIB)(emshap.o) \
$(LIB)(emshcv.o) \
$(LIB)(emshdw.o) \
$(LIB)(emshge.o) \
$(LIB)(emshot.o) \
$(LIB)(emshqa.o) \
$(LIB)(emshqq.o) \
$(LIB)(emshr1.o) \
$(LIB)(emshrg.o) \
$(LIB)(emshrt.o) \
$(LIB)(emshsu.o) \
$(LIB)(emshtr.o) \
$(LIB)(eqbd.o) \
$(LIB)(evlmsh.o) \
$(LIB)(evlssd.o) \
$(LIB)(extrm2.o) \
$(LIB)(facbd.o) \
$(LIB)(fcourb.o) \
$(LIB)(flipq.o) \
$(LIB)(fndra.o) \
$(LIB)(fndrs.o) \
$(LIB)(fndrsp.o) \
$(LIB)(fouvri.o) \
$(LIB)(freed.o) \
$(LIB)(gauspp.o) \
$(LIB)(gecran.o) \
$(LIB)(genadj.o) \
$(LIB)(genba1.o) \
$(LIB)(genbas.o) \
$(LIB)(gene12.o) \
$(LIB)(gener2.o) \
$(LIB)(genera.o) \
$(LIB)(genspl.o) \
$(LIB)(gibbs1.o) \
$(LIB)(gibbs2.o) \
$(LIB)(gibbsa.o) \
$(LIB)(gibbsb.o) \
$(LIB)(gibbsc.o) \
$(LIB)(gibbsd.o) \
$(LIB)(gibbsi.o) \
$(LIB)(gibbst.o) \
$(LIB)(gibbsv.o) \
$(LIB)(gmshq.o) \
$(LIB)(gmshq0.o) \
$(LIB)(gmshqq.o) \
$(LIB)(gnin.o) \
$(LIB)(gnop5.o) \
$(LIB)(inimn.o) \
$(LIB)(init2.o) \
$(LIB)(innum.o) \
$(LIB)(inquot.o) \
$(LIB)(intext.o) \
$(LIB)(invers.o) \
$(LIB)(itc1c2.o) \
$(LIB)(itd1d.o) \
$(LIB)(itrace.o) \
$(LIB)(itspxx.o) \
$(LIB)(ligne.o) \
$(LIB)(lngelm.o) \
$(LIB)(longsp.o) \
$(LIB)(lookdo.o) \
$(LIB)(lstrgl.o) \
$(LIB)(menumk.o) \
$(LIB)(mkdesi.o) \
$(LIB)(msha1p.o) \
$(LIB)(mshcvx.o) \
$(LIB)(mshcxi.o) \
$(LIB)(mshdr1.o) \
$(LIB)(mshdrw.o) \
$(LIB)(mshdwe.o) \
$(LIB)(mshele.o) \
$(LIB)(mshfr1.o) \
$(LIB)(mshfr2.o) \
$(LIB)(mshfrt.o) \
$(LIB)(mshfsm.o) \
$(LIB)(mshfss.o) \
$(LIB)(mshgpt.o) \
$(LIB)(mshlcl.o) \
$(LIB)(mshopt.o) \
$(LIB)(mshptg.o) \
$(LIB)(mshrgl.o) \
$(LIB)(mshrnm.o) \
$(LIB)(mshtr1.o) \
$(LIB)(mshtri.o) \
$(LIB)(mshvoi.o) \
$(LIB)(nbrfs.o) \
$(LIB)(nbrfsd.o) \
$(LIB)(nodelm.o) \
$(LIB)(nodlig.o) \
$(LIB)(noeud2.o) \
$(LIB)(noirci.o) \
$(LIB)(nxadja.o) \
$(LIB)(overdc.o) \
$(LIB)(pa03ad.o) \
$(LIB)(pjp1c1.o) \
$(LIB)(pjp1d.o) \
$(LIB)(pkcomp.o) \
$(LIB)(pkdomn.o) \
$(LIB)(proche.o) \
$(LIB)(ptangc.o) \
$(LIB)(ptgcc.o) \
$(LIB)(qboite.o) \
$(LIB)(razbd.o) \
$(LIB)(raztag.o) \
$(LIB)(refelm.o) \
$(LIB)(refext.o) \
$(LIB)(reselm.o) \
$(LIB)(restbd.o) \
$(LIB)(rfaret.o) \
$(LIB)(rfsomm.o) \
$(LIB)(rot2d.o) \
$(LIB)(rpcnt1.o) \
$(LIB)(rpcnt2.o) \
$(LIB)(rtbd.o) \
$(LIB)(sauvbd.o) \
$(LIB)(scan0.o) \
$(LIB)(scrtch.o) \
$(LIB)(sens.o) \
$(LIB)(softcp.o) \
$(LIB)(sproch.o) \
$(LIB)(srtri2.o) \
$(LIB)(strint.o) \
$(LIB)(surfa.o) \
$(LIB)(surfs.o) \
$(LIB)(surfsp.o) \
$(LIB)(testpx.o) \
$(LIB)(topocc.o) \
$(LIB)(tproch.o) \
$(LIB)(traspl.o) \
$(LIB)(trl2d.o) \
$(LIB)(unfiss.o) \
$(LIB)(vbdmsh.o) \
$(LIB)(veribd.o) \
$(LIB)(verifc.o) \
$(LIB)(verifd.o) \
$(LIB)(verift.o) \
$(LIB)(voirco.o) \
$(LIB)(voirdo.o) \
$(LIB)(wtrace.o) \
$(LIB)(xyacur.o) \
$(LIB)(ygibbs.o)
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

acnt.f:../include/emc2_commons.ins 
	touch $@
acurxy.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
addms1.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
addmsh.f:../include/emc2_commons.ins 
	touch $@
addnop.f:../include/emc2_commons.ins 
	touch $@
addomn.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
addray.f:../include/emc2_cr8.ins 
	touch $@
addref.f:../include/emc2_commons.ins 
	touch $@
adjatr.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
afcalc.f:../include/emc2_commons.ins 
	touch $@
afetat.f:../include/emc2_commons.ins 
	touch $@
affich.f:../include/emc2_commons.ins 
	touch $@
afmenu.f:../include/emc2_commons.ins 
	touch $@
aligne.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
alloc.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
anal0.f:../include/designation.ins 
	touch $@
anal1.f:../include/gecran.ins 
	touch $@
anal2.f:../include/genera.ins 
	touch $@
anal3.f:../include/constr.ins 
	touch $@
anal5.f:../include/appli2.ins 
	touch $@
anal6.f:../include/appli3.ins 
	touch $@
appli2.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
appli3.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
aproch.f:../include/emc2_commons.ins 
	touch $@
atgadj.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
bd2bd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
bd2bd3.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
bd2bdg.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
bd3bd.f:../include/emc2_commons.ins 
	touch $@
bd3bd2.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
bdbd2.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
bsd1d2.f:../include/emc2_cr8.ins 
	touch $@
calcul.f:../include/emc2_commons.ins 
	touch $@
ccctg3.f:../include/emc2_cr8.ins 
	touch $@
ccntc.f:../include/emc2_cr8.ins 
	touch $@
chtrgl.f:../include/emc2_commons.ins 
	touch $@
cnqasy.f:../include/emc2_cr8.ins 
	touch $@
cnqcc2.f:../include/emc2_cr8.ins 
	touch $@
cnqdrt.f:../include/emc2_cr8.ins 
	touch $@
cnqint.f:../include/emc2_cr8.ins 
	touch $@
cnqp.f:../include/emc2_cr8.ins 
	touch $@
cnstr2.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
cohefi.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
coherx.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
colorf.f:../include/emc2_cr8.ins 
	touch $@
compres.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
connex.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
cr8.f:../include/emc2_cr8.ins 
	touch $@
ctgccc.f:../include/emc2_cr8.ins 
	touch $@
cutpc.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
degen.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
demkmn.f:../include/emc2_commons.ins 
	touch $@
design.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
dofiss.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
dp1d1a.f:../include/emc2_cr8.ins 
	touch $@
draw.f:../include/emc2_cr8.ins 
	touch $@
drawa.f:../include/emc2_commons.ins 
	touch $@
drawad.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
drawbd.f:../include/emc2_commons.ins 
	touch $@
drawc.f:../include/emc2_cr8.ins 
	touch $@
drawd.f:../include/emc2_cr8.ins 
	touch $@
drawfl.f:../include/emc2_commons.ins 
	touch $@
drawmk.f:../include/emc2_commons.ins 
	touch $@
drawp.f:../include/emc2_commons.ins 
	touch $@
drawq.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
draws.f:../include/emc2_commons.ins 
	touch $@
drawsp.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
drp1p2.f:../include/emc2_cr8.ins 
	touch $@
drwmsh.f:../include/emc2_commons.ins 
	touch $@
dtc1c2.f:../include/emc2_cr8.ins 
	touch $@
dtcodo.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
dtdomn.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
dtp1sp.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
dtp1xx.f:../include/emc2_cr8.ins 
	touch $@
dumpad.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
dumpbd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
ecrms1.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
ecrmsh.f:../include/emc2_commons.ins 
	touch $@
ecrnop.f:../include/emc2_commons.ins 
	touch $@
emshdw.f:../include/emc2_cr8.ins 
	touch $@
emshge.f:../include/emc2_commons.ins 
	touch $@
emshqa.f:../include/emc2_commons.ins 
	touch $@
emshqq.f:../include/emc2_commons.ins 
	touch $@
emshr1.f:../include/emc2_commons.ins 
	touch $@
emshrg.f:../include/emc2_commons.ins 
	touch $@
emshtr.f:../include/emc2_commons.ins 
	touch $@
eqbd.f:../include/emc2_commons.ins 
	touch $@
evlmsh.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
evlssd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
extrm2.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
facbd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
flipq.f:../include/emc2_commons.ins 
	touch $@
fndra.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
fndrs.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
fndrsp.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
freed.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
gecran.f:../include/emc2_commons.ins 
	touch $@
genadj.f:../include/emc2_commons.ins 
	touch $@
genba1.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
genbas.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
gene12.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
gener2.f:../include/emc2_commons.ins 
	touch $@
genera.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
gibbsv.f:../include/emc2_commons.ins 
	touch $@
gmshq.f:../include/emc2_commons.ins 
	touch $@
gmshq0.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
gmshqq.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
gnin.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
gnop5.f:../include/emc2_commons.ins 
	touch $@
inimn.f:../include/emc2_commons.ins 
	touch $@
init2.f:../include/emc2_commons.ins 
	touch $@
innum.f:../include/emc2_commons.ins 
	touch $@
intext.f:../include/emc2_commons.ins 
	touch $@
invers.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
itc1c2.f:../include/emc2_cr8.ins 
	touch $@
itd1d.f:../include/emc2_cr8.ins 
	touch $@
itrace.f:../include/emc2_commons.ins 
	touch $@
itspxx.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
ligne.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
lngelm.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
longsp.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
lookdo.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
lstrgl.f:../include/emc2_commons.ins 
	touch $@
menumk.f:../include/emc2_commons.ins 
	touch $@
mkdesi.f:../include/emc2_commons.ins 
	touch $@
mshdr1.f:../include/emc2_cr8.ins 
	touch $@
mshdrw.f:../include/emc2_cr8.ins 
	touch $@
mshdwe.f:../include/emc2_commons.ins 
	touch $@
mshele.f:../include/emc2_commons.ins 
	touch $@
mshfrt.f:../include/emc2_cr8.ins 
	touch $@
mshfsm.f:../include/emc2_commons.ins 
	touch $@
mshfss.f:../include/emc2_commons.ins 
	touch $@
mshptg.f:../include/emc2_cr8.ins 
	touch $@
mshrnm.f:../include/emc2_commons.ins 
	touch $@
nbrfs.f:../include/emc2_commons.ins 
	touch $@
nbrfsd.f:../include/emc2_commons.ins 
	touch $@
nodelm.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
nodlig.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
noeud2.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
noirci.f:../include/emc2_commons.ins 
	touch $@
nxadja.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
overdc.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
pjp1c1.f:../include/emc2_cr8.ins 
	touch $@
pjp1d.f:../include/emc2_cr8.ins 
	touch $@
pkcomp.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
pkdomn.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
proche.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
ptangc.f:../include/emc2_commons.ins 
	touch $@
ptgcc.f:../include/emc2_cr8.ins 
	touch $@
qboite.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
razbd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
refelm.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
refext.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
reselm.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
restbd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
rfaret.f:../include/emc2_commons.ins 
	touch $@
rfsomm.f:../include/emc2_commons.ins 
	touch $@
rtbd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
sauvbd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
scan0.f:../include/emc2_abrev.ins ../include/emc2_commons.ins 
	touch $@
scrtch.f:../include/emc2_commons.ins 
	touch $@
sens.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
softcp.f:../include/emc2_commons.ins 
	touch $@
sproch.f:../include/emc2_commons.ins 
	touch $@
surfa.f:../include/emc2_cr8.ins 
	touch $@
surfsp.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
testpx.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
topocc.f:../include/emc2_cr8.ins 
	touch $@
tproch.f:../include/emc2_commons.ins 
	touch $@
unfiss.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
vbdmsh.f:../include/emc2_commons.ins 
	touch $@
veribd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
verifc.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
verifd.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
verift.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
voirco.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
voirdo.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
wtrace.f:../include/emc2_commons.ins 
	touch $@
xyacur.f:../include/emc2_commons.ins ../include/ext_flisp.ins 
	touch $@
ygibbs.f:../include/emc2_commons.ins 
	touch $@
