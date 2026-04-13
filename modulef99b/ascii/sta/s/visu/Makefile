# Nombre_de_fichiers_.fc : 255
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
$(LIB)(accept_occ.o) \
$(LIB)(action.o) \
$(LIB)(adaptc.o) \
$(LIB)(add_occ.o) \
$(LIB)(adnop5.o) \
$(LIB)(aff_2d.o) \
$(LIB)(aff_3d.o) \
$(LIB)(aff_elm1.o) \
$(LIB)(aff_elm2.o) \
$(LIB)(aff_equa.o) \
$(LIB)(aff_mdf.o) \
$(LIB)(affcom.o) \
$(LIB)(afffen.o) \
$(LIB)(afiche.o) \
$(LIB)(alloc_obj.o) \
$(LIB)(analy1.o) \
$(LIB)(angfac.o) \
$(LIB)(aprxlcur.o) \
$(LIB)(aprxlcur4.o) \
$(LIB)(auto_fmark.o) \
$(LIB)(balanc.o) \
$(LIB)(balbak.o) \
$(LIB)(cangln.o) \
$(LIB)(cbary3.o) \
$(LIB)(cbary4.o) \
$(LIB)(ccube.o) \
$(LIB)(cdiv.o) \
$(LIB)(cfbary3.o) \
$(LIB)(cfbary4.o) \
$(LIB)(choix_rep.o) \
$(LIB)(cleare.o) \
$(LIB)(clique_fen.o) \
$(LIB)(compss.o) \
$(LIB)(convtv.o) \
$(LIB)(copy_iso.o) \
$(LIB)(copyc.o) \
$(LIB)(copyg.o) \
$(LIB)(couleur.o) \
$(LIB)(creer_fen.o) \
$(LIB)(creer_obj.o) \
$(LIB)(creer_occ.o) \
$(LIB)(critical2.o) \
$(LIB)(criticaltet.o) \
$(LIB)(criticaltri.o) \
$(LIB)(critictet.o) \
$(LIB)(critictri.o) \
$(LIB)(ctrl_iso.o) \
$(LIB)(cubepp.o) \
$(LIB)(cut_tetra.o) \
$(LIB)(cut_triang.o) \
$(LIB)(de_alloc.o) \
$(LIB)(degrad_iso.o) \
$(LIB)(det_objj.o) \
$(LIB)(det_occ.o) \
$(LIB)(draw_3d.o) \
$(LIB)(draw_axes.o) \
$(LIB)(draw_fleche.o) \
$(LIB)(drwfen.o) \
$(LIB)(drwlcur2.o) \
$(LIB)(drwlcur3.o) \
$(LIB)(drwseg1.o) \
$(LIB)(drwseg2.o) \
$(LIB)(drwtens.o) \
$(LIB)(dump1.o) \
$(LIB)(ecran_ctrl.o) \
$(LIB)(edit_iso.o) \
$(LIB)(eigvct2.o) \
$(LIB)(eigvct3.o) \
$(LIB)(elmhes.o) \
$(LIB)(eltran.o) \
$(LIB)(equaplan.o) \
$(LIB)(equpl.o) \
$(LIB)(exit_fen.o) \
$(LIB)(expnd.o) \
$(LIB)(extr_msh3.o) \
$(LIB)(facf.o) \
$(LIB)(find_obj.o) \
$(LIB)(flec2.o) \
$(LIB)(flec3.o) \
$(LIB)(future.o) \
$(LIB)(gen_fonc.o) \
$(LIB)(gen_h.o) \
$(LIB)(gen_q.o) \
$(LIB)(gen_ref.o) \
$(LIB)(gen_s.o) \
$(LIB)(gen_sec.o) \
$(LIB)(gen_sections.o) \
$(LIB)(gen_tri.o) \
$(LIB)(get_obj.o) \
$(LIB)(getbit.o) \
$(LIB)(getchn.o) \
$(LIB)(getfen.o) \
$(LIB)(getset.o) \
$(LIB)(getzop.o) \
$(LIB)(grow_fen.o) \
$(LIB)(hardcopy.o) \
$(LIB)(hcodf.o) \
$(LIB)(help1.o) \
$(LIB)(helpp.o) \
$(LIB)(hitcom.o) \
$(LIB)(hpi4r3.o) \
$(LIB)(hpi5r3.o) \
$(LIB)(hqr.o) \
$(LIB)(hqr2.o) \
$(LIB)(image.o) \
$(LIB)(inelm.o) \
$(LIB)(ini402.o) \
$(LIB)(ini404.o) \
$(LIB)(ini405.o) \
$(LIB)(ini406.o) \
$(LIB)(ini407.o) \
$(LIB)(ini_com_voir.o) \
$(LIB)(ini_coul.o) \
$(LIB)(ini_coupe.o) \
$(LIB)(ini_decor.o) \
$(LIB)(ini_decor1.o) \
$(LIB)(ini_decor2.o) \
$(LIB)(ini_deforme.o) \
$(LIB)(ini_fonc_aff.o) \
$(LIB)(ini_fonction.o) \
$(LIB)(ini_iso1.o) \
$(LIB)(ini_iso2.o) \
$(LIB)(ini_iso4.o) \
$(LIB)(ini_iso5.o) \
$(LIB)(ini_iso6.o) \
$(LIB)(ini_isoval.o) \
$(LIB)(ini_lecture.o) \
$(LIB)(ini_menu.o) \
$(LIB)(ini_menus.o) \
$(LIB)(ini_solution.o) \
$(LIB)(ini_tenseur.o) \
$(LIB)(ini_vecteur.o) \
$(LIB)(ini_visu3d.o) \
$(LIB)(inisdo.o) \
$(LIB)(initbas.o) \
$(LIB)(initf.o) \
$(LIB)(initialisat.o) \
$(LIB)(inivsd.o) \
$(LIB)(interpol_col.o) \
$(LIB)(intertri.o) \
$(LIB)(intet.o) \
$(LIB)(intri.o) \
$(LIB)(invbas.o) \
$(LIB)(invmat3.o) \
$(LIB)(isovaleur.o) \
$(LIB)(itvs.o) \
$(LIB)(lec_c.o) \
$(LIB)(lec_emc2.o) \
$(LIB)(lec_msh2.o) \
$(LIB)(lec_msh3.o) \
$(LIB)(lgncur2.o) \
$(LIB)(lire_b.o) \
$(LIB)(lire_bl.o) \
$(LIB)(lire_c.o) \
$(LIB)(lire_coor.o) \
$(LIB)(lire_emc2.o) \
$(LIB)(lire_geom.o) \
$(LIB)(lire_mail.o) \
$(LIB)(lire_msh2.o) \
$(LIB)(lire_msh3.o) \
$(LIB)(lire_nopo.o) \
$(LIB)(lire_obj.o) \
$(LIB)(lire_tae.o) \
$(LIB)(lister_obj.o) \
$(LIB)(lookk.o) \
$(LIB)(mark_fen.o) \
$(LIB)(markf.o) \
$(LIB)(mk_nopo.o) \
$(LIB)(mode_coupe.o) \
$(LIB)(modif_ecran.o) \
$(LIB)(modif_menus.o) \
$(LIB)(motcle.o) \
$(LIB)(move_fen.o) \
$(LIB)(mxchmp.o) \
$(LIB)(nomgraph.o) \
$(LIB)(normpl.o) \
$(LIB)(notaut.o) \
$(LIB)(on_arete.o) \
$(LIB)(on_peau.o) \
$(LIB)(plan3c.o) \
$(LIB)(plan3p.o) \
$(LIB)(plans_vue.o) \
$(LIB)(pois3d.o) \
$(LIB)(pop_fen.o) \
$(LIB)(prfmat.o) \
$(LIB)(print_obj.o) \
$(LIB)(prmp1.o) \
$(LIB)(prmp3.o) \
$(LIB)(prmv1.o) \
$(LIB)(prmv3.o) \
$(LIB)(prp_menus.o) \
$(LIB)(ptcritic.o) \
$(LIB)(puisse.o) \
$(LIB)(pushxyz.o) \
$(LIB)(qcoiso.o) \
$(LIB)(qextrm.o) \
$(LIB)(qnu_voisins.o) \
$(LIB)(qualite_tet.o) \
$(LIB)(qualite_tri.o) \
$(LIB)(quid.o) \
$(LIB)(quidelm.o) \
$(LIB)(reflxg.o) \
$(LIB)(resfen.o) \
$(LIB)(retirer_obj.o) \
$(LIB)(rg.o) \
$(LIB)(rpr.o) \
$(LIB)(rxvoid.o) \
$(LIB)(savfen.o) \
$(LIB)(seg2d.o) \
$(LIB)(segg.o) \
$(LIB)(setbit.o) \
$(LIB)(setvisu3d.o) \
$(LIB)(sizeof.o) \
$(LIB)(soft_copy.o) \
$(LIB)(solution.o) \
$(LIB)(surface.o) \
$(LIB)(tens2.o) \
$(LIB)(tens3.o) \
$(LIB)(tiso3d.o) \
$(LIB)(tisop1.o) \
$(LIB)(touch_fen.o) \
$(LIB)(trace.o) \
$(LIB)(trxiso.o) \
$(LIB)(trxref.o) \
$(LIB)(v_ishrink.o) \
$(LIB)(v_shrink.o) \
$(LIB)(v_tetra.o) \
$(LIB)(valmotcle.o) \
$(LIB)(valsol.o) \
$(LIB)(vois_peau.o) \
$(LIB)(volume.o) \
$(LIB)(volume4.o) \
$(LIB)(xgnumm.o) \
$(LIB)(xgread.o) \
$(LIB)(xtrefe.o) \
$(LIB)(xtriso.o) \
$(LIB)(yg.o) \
$(LIB)(yganal.o) \
$(LIB)(ygcode.o) \
$(LIB)(ygcomp.o) \
$(LIB)(ygconv.o) \
$(LIB)(ygdbug.o) \
$(LIB)(ygdcl.o) \
$(LIB)(yggen1.o) \
$(LIB)(yggen2.o) \
$(LIB)(yggen3.o) \
$(LIB)(yggraph.o) \
$(LIB)(yglist.o) \
$(LIB)(ygpack.o) \
$(LIB)(ygpshc.o) \
$(LIB)(ygrun.o) \
$(LIB)(ygscan.o) \
$(LIB)(ygtnam.o) \
$(LIB)(ygtype.o) \
$(LIB)(ygupty.o)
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

accept_occ.f:../include/td2d.ins 
	touch $@
action.f:../include/bds.ins ../include/lgparam.ins ../include/td2d.ins 
	touch $@
adaptc.f:../include/td2d.ins 
	touch $@
add_occ.f:../include/td2d.ins 
	touch $@
aff_2d.f:../include/bds.ins ../include/td2d.ins 
	touch $@
aff_3d.f:../include/bds.ins ../include/td2d.ins 
	touch $@
aff_elm1.f:../include/td2d.ins 
	touch $@
aff_elm2.f:../include/td2d.ins 
	touch $@
aff_equa.f:../include/td2d.ins 
	touch $@
aff_mdf.f:../include/bds.ins ../include/td2d.ins 
	touch $@
affcom.f:../include/td2d.ins 
	touch $@
afffen.f:../include/bds.ins ../include/td2d.ins 
	touch $@
afiche.f:../include/td2d.ins 
	touch $@
alloc_obj.f:../include/bds.ins ../include/td2d.ins 
	touch $@
analy1.f:../include/action_datas.ins 
	touch $@
aprxlcur.f:../include/td2d.ins 
	touch $@
auto_fmark.f:../include/td2d.ins 
	touch $@
cangln.f:../include/td2d.ins 
	touch $@
ccube.f:../include/td2d.ins 
	touch $@
cleare.f:../include/td2d.ins 
	touch $@
clique_fen.f:../include/td2d.ins 
	touch $@
copy_iso.f:../include/td2d.ins ../include/td2d_ecran.ftn_ins 
	touch $@
copyg.f:../include/bds.ins ../include/td2d.ins 
	touch $@
couleur.f:../include/couleur.ftn_ins ../include/td2d.ins 
	touch $@
creer_fen.f:../include/td2d.ins 
	touch $@
creer_obj.f:../include/td2d.ins 
	touch $@
creer_occ.f:../include/td2d.ins 
	touch $@
critical2.f:../include/bds.ins ../include/td2d.ins 
	touch $@
criticaltet.f:../include/bds.ins ../include/td2d.ins 
	touch $@
criticaltri.f:../include/bds.ins ../include/td2d.ins 
	touch $@
critictri.f:../include/td2d.ins 
	touch $@
ctrl_iso.f:../include/td2d.ins 
	touch $@
cut_tetra.f:../include/td2d.ins 
	touch $@
cut_triang.f:../include/td2d.ins 
	touch $@
de_alloc.f:../include/bds.ins ../include/td2d.ins 
	touch $@
degrad_iso.f:../include/td2d.ins 
	touch $@
det_objj.f:../include/bds.ins ../include/td2d.ins 
	touch $@
det_occ.f:../include/bds.ins ../include/td2d.ins 
	touch $@
draw_3d.f:../include/td2d.ins 
	touch $@
draw_axes.f:../include/td2d.ins 
	touch $@
draw_fleche.f:../include/td2d_params.ins 
	touch $@
drwfen.f:../include/td2d.ins 
	touch $@
drwlcur2.f:../include/td2d.ins 
	touch $@
drwlcur3.f:../include/td2d.ins 
	touch $@
drwseg1.f:../include/td2d_params.ins 
	touch $@
drwseg2.f:../include/td2d_params.ins 
	touch $@
drwtens.f:../include/td2d.ins 
	touch $@
dump1.f:../include/yg_mots_cles.ins 
	touch $@
ecran_ctrl.f:../include/td2d.ins 
	touch $@
edit_iso.f:../include/lgparam.ins ../include/td2d.ins 
	touch $@
equaplan.f:../include/lgparam.ins ../include/td2d.ins 
	touch $@
exit_fen.f:../include/td2d.ins 
	touch $@
extr_msh3.f:../include/td2d.ins 
	touch $@
facf.f:../include/td2d.ins 
	touch $@
find_obj.f:../include/td2d.ins 
	touch $@
flec2.f:../include/td2d.ins 
	touch $@
gen_fonc.f:../include/bds.ins ../include/lgparam.ins ../include/td2d.ins 
	touch $@
gen_h.f:../include/td2d.ins 
	touch $@
gen_q.f:../include/td2d.ins 
	touch $@
gen_ref.f:../include/td2d.ins 
	touch $@
gen_s.f:../include/td2d.ins 
	touch $@
gen_sec.f:../include/bds.ins ../include/td2d.ins 
	touch $@
gen_sections.f:../include/bds.ins ../include/td2d.ins 
	touch $@
gen_tri.f:../include/td2d.ins 
	touch $@
get_obj.f:../include/td2d.ins 
	touch $@
getbit.f:../include/td2d.ins 
	touch $@
getfen.f:../include/td2d.ins 
	touch $@
getset.f:../include/bds.ins ../include/td2d.ins 
	touch $@
getzop.f:../include/td2d.ins 
	touch $@
grow_fen.f:../include/td2d.ins 
	touch $@
help1.f:../include/td2d.ins ../include/yg_mots_cles.ins 
	touch $@
helpp.f:../include/key_board.ins ../include/td2d.ins 
	touch $@
hitcom.f:../include/td2d.ins 
	touch $@
image.f:../include/td2d.ins 
	touch $@
inelm.f:../include/td2d.ins 
	touch $@
ini402.f:../include/lgparam.ins ../include/td2d.ins 
	touch $@
ini404.f:../include/lgparam.ins ../include/td2d.ins 
	touch $@
ini405.f:../include/lgparam.ins ../include/td2d.ins 
	touch $@
ini406.f:../include/lgparam.ins ../include/td2d.ins 
	touch $@
ini407.f:../include/td2d.ins 
	touch $@
ini_com_voir.f:../include/td2d.ins 
	touch $@
ini_coul.f:../include/td2d.ins 
	touch $@
ini_coupe.f:../include/td2d.ins 
	touch $@
ini_decor.f:../include/td2d.ins 
	touch $@
ini_decor1.f:../include/td2d.ins 
	touch $@
ini_decor2.f:../include/td2d.ins 
	touch $@
ini_deforme.f:../include/td2d.ins 
	touch $@
ini_fonc_aff.f:../include/td2d.ins 
	touch $@
ini_fonction.f:../include/td2d.ins 
	touch $@
ini_iso1.f:../include/td2d.ins 
	touch $@
ini_iso2.f:../include/td2d.ins 
	touch $@
ini_iso4.f:../include/td2d.ins 
	touch $@
ini_iso5.f:../include/td2d.ins 
	touch $@
ini_iso6.f:../include/td2d.ins 
	touch $@
ini_isoval.f:../include/td2d.ins 
	touch $@
ini_lecture.f:../include/td2d.ins 
	touch $@
ini_menu.f:../include/lgparam.ins ../include/td2d.ins 
	touch $@
ini_menus.f:../include/td2d.ins 
	touch $@
ini_solution.f:../include/td2d.ins 
	touch $@
ini_tenseur.f:../include/td2d.ins 
	touch $@
ini_vecteur.f:../include/td2d.ins 
	touch $@
ini_visu3d.f:../include/td2d.ins 
	touch $@
inisdo.f:../include/td2d.ins 
	touch $@
initbas.f:../include/td2d.ins 
	touch $@
initf.f:../include/td2d.ins 
	touch $@
initialisat.f:../include/td2d.ins 
	touch $@
inivsd.f:../include/td2d.ins 
	touch $@
intertri.f:../include/td2d.ins 
	touch $@
invbas.f:../include/td2d.ins 
	touch $@
isovaleur.f:../include/td2d.ins ../include/td2d_ecran.ftn_ins 
	touch $@
lec_c.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lec_emc2.f:../include/td2d.ins 
	touch $@
lec_msh2.f:../include/td2d.ins 
	touch $@
lec_msh3.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lgncur2.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_b.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_bl.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_c.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_coor.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_emc2.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_geom.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_mail.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_msh2.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_msh3.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_nopo.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_obj.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lire_tae.f:../include/bds.ins ../include/td2d.ins 
	touch $@
lister_obj.f:../include/td2d.ins 
	touch $@
lookk.f:../include/bds.ins ../include/td2d.ins 
	touch $@
mark_fen.f:../include/td2d.ins 
	touch $@
markf.f:../include/td2d.ins 
	touch $@
mk_nopo.f:../include/td2d.ins 
	touch $@
mode_coupe.f:../include/td2d.ins 
	touch $@
modif_ecran.f:../include/td2d.ins 
	touch $@
modif_menus.f:../include/td2d.ins 
	touch $@
motcle.f:../include/yg_mots_cles.ins 
	touch $@
move_fen.f:../include/td2d.ins 
	touch $@
mxchmp.f:../include/td2d.ins 
	touch $@
nomgraph.f:../include/td2d.ins 
	touch $@
normpl.f:../include/td2d.ins 
	touch $@
plan3c.f:../include/td2d.ins 
	touch $@
plan3p.f:../include/td2d.ins 
	touch $@
plans_vue.f:../include/td2d.ins 
	touch $@
pop_fen.f:../include/td2d.ins 
	touch $@
print_obj.f:../include/bds.ins ../include/td2d.ins 
	touch $@
prp_menus.f:../include/td2d.ins 
	touch $@
ptcritic.f:../include/bds.ins ../include/td2d.ins 
	touch $@
puisse.f:../include/td2d.ins 
	touch $@
pushxyz.f:../include/td2d.ins 
	touch $@
qcoiso.f:../include/td2d.ins 
	touch $@
qextrm.f:../include/td2d.ins 
	touch $@
qnu_voisins.f:../include/td2d.ins 
	touch $@
quid.f:../include/bds.ins ../include/td2d.ins 
	touch $@
quidelm.f:../include/td2d.ins 
	touch $@
reflxg.f:../include/key_board.ins ../include/td2d.ins ../include/yg.param.ins 
	touch $@
resfen.f:../include/td2d.ins 
	touch $@
retirer_obj.f:../include/td2d.ins 
	touch $@
savfen.f:../include/td2d.ins 
	touch $@
setbit.f:../include/td2d.ins 
	touch $@
setvisu3d.f:../include/td2d.ins 
	touch $@
sizeof.f:../include/bds.ins ../include/td2d.ins 
	touch $@
soft_copy.f:../include/td2d.ins 
	touch $@
solution.f:../include/bds.ins ../include/td2d.ins 
	touch $@
tens2.f:../include/td2d.ins 
	touch $@
tens3.f:../include/td2d.ins 
	touch $@
touch_fen.f:../include/td2d.ins 
	touch $@
trxiso.f:../include/td2d.ins 
	touch $@
trxref.f:../include/td2d.ins 
	touch $@
v_ishrink.f:../include/td2d_params.ins 
	touch $@
v_shrink.f:../include/td2d_params.ins 
	touch $@
valmotcle.f:../include/yg_mots_cles.ins 
	touch $@
xgnumm.f:../include/genere.ins ../include/td2d.ins 
	touch $@
xgread.f:../include/genere.ins ../include/td2d.ins 
	touch $@
xtrefe.f:../include/bds.ins ../include/td2d.ins 
	touch $@
xtriso.f:../include/bds.ins ../include/td2d.ins 
	touch $@
yg.f:../include/bds.ins ../include/genere.ins ../include/td2d.ins 
	touch $@
yganal.f:../include/td2d_params.ins ../include/yg_datas.ins 
	touch $@
ygcomp.f:../include/td2d.ins 
	touch $@
ygconv.f:../include/genere.ins ../include/td2d_params.ins 
	touch $@
ygdbug.f:../include/td2d_params.ins 
	touch $@
ygdcl.f:../include/td2d_params.ins 
	touch $@
yggen1.f:../include/genere.ins ../include/td2d_params.ins 
	touch $@
yggen2.f:../include/genere.ins ../include/td2d_params.ins 
	touch $@
yggen3.f:../include/genere.ins ../include/td2d_params.ins 
	touch $@
yggraph.f:../include/bds.ins ../include/genere.ins ../include/td2d.ins 
	touch $@
yglist.f:../include/genere.ins ../include/td2d_params.ins 
	touch $@
ygpshc.f:../include/genere.ins ../include/td2d_params.ins 
	touch $@
ygrun.f:../include/bds.ins ../include/genere.ins ../include/td2d.ins 
	touch $@
ygscan.f:../include/genere.ins ../include/td2d.ins ../include/yg_mots_cles.ins 
	touch $@
ygtnam.f:../include/td2d_params.ins 
	touch $@
ygupty.f:../include/genere.ins ../include/td2d_params.ins 
	touch $@
