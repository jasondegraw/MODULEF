# 1/ IDENTIFIEURS DES PERIPHERIQUES

# LISTE DES PERIPHERIQUES GRAPHIQUES DISPONIBLES :

# apollo             : APOLLO automatique en direct utilisateur
# spectrum_apollo    : VERSATEK (SPECTRUM logiciel INRIA-APOLLO)
# spectrum_versaplot : VERSATEK(SPECTRUM avec logiciel VERSAPLOT)
# v80_apollo         : VERSATEK (V80 logiciel INRIA-APOLLO)
# benson             : BENSON sortie uniquement
# brigitte           : BRIGITTE
# gks_plot10_entree  : METAFILE PLOT10 - GKS V3 (entrees possibles)
# gks_plot10         : METAFILE PLOT10 GKS V3
# gks_gral           : PERIPHERIQUE UTILISANT GKSGRAL
# gks_gral_metafile  : DEFINIR LES ACTIONS POUR UNE METAFILE (EN SORTIE) GKSGRAL
# gks_sun            : GKS POUR SUN EN SORTIE
# hpgl               : PERIPHERIQUE TABLE TRACANTE A COMMANDES HP-GL
# ibm_gddm           : IBM-GDDM ENVIRONMENT
# imprimante         : IMPRIMANTE
# phigs_apollo       : PHIGS POUR APOLLO EN SORTIE
# postscript         : POSTSCRIPT (LaserWriter) Version 2.07
# silicon            : SILICON GRAPHICS  (ENTREES POSSIBLES)
# sun_core           : SUNCORE    (entrees possibles)
# sun_pixrect        : SUNVIEW PIXRECT (entrees possibles)
# tektronix_4014     : TEKTRONIX 4014 (generation directe du code)
# tektronix_plotter  : PLOTTER TEKTRONIX (quasi compatible 4014)
# tektronix_plot10   : TEKTRONIX (logiciel PLOT 10) (entrees possibles)
# tektronix_4107     : TEKTRONIX  4107 (entrees possibles)
# tektronix_4105     : TEKTRONIX 4105   (entrees possibles)
# vax                : VAXStation  sous UIS   (entrees possibles)
# x11                : X_WINDOW VERSION 11 (entrees possibles)

# SELECTION DES PERIPHERIQUES GRAPHIQUES :

# ATTENTION : EN GENERAL, TOUS LES PERIPHERIQUES NE SONT PAS COMPILABLES SUR VOTRE MACHINE
# LIMITEZ VOUS AUX PERIPHERIQUES NECESSAIRES

# EXEMPLES :
# x11 postscript 
# choix INRIA sur SUN :
#  x11 postscript
# choix INRIA sur HP/APOLLO :
# apollo postscript x11 
    
# INSEREZ LA LISTE DES PERIPHERIQUES : (ne pas mettre le caractere diese en debut de ligne)
x11 postscript 

--------------------------------------------------------------------------------------------

# 2/ DESCRIPTIONS DES PERIPHERIQUES

apollo : APOLLO automatique en direct utilisateur
  p_apollo    perif5.f itrct5.f
  fonts.f print_err.f print_error.f sysdmfonts.ins hrdcp5.f copie_screen.f hard80.f
  savimg.f symbole_centre.f thick_multiline.f uncar_apollo.f curseur_direct.f 
  key_board.ins set_curseur.f 

spectrum_apollo : VERSATEK (SPECTRUM logiciel INRIA-APOLLO)
  p_apollo   perif8.f itrctx.f
  attach_vers_file.f detach_vers_file.f fonts.f print_err.f print_error.f sysdmfonts.ins
  output_vers_file.f send_image.f strvec_vers_file.f set_bit_map_pat.f set_pat_fill.f
  thick_multiline.f spectrum_rvb.ins

spectrum_versaplot : VERSATEK(SPECTRUM avec logiciel VERSAPLOT)
  p_apollo   perifb.f itrctx.f
  spectrum_rvb.ins

v80_apollo : VERSATEK (V80 logiciel INRIA-APOLLO)
  p_apollo   perifc.f  itrctx.f
  fonts.f print_err.f print_error.f sysdmfonts.ins thick_multiline.f

benson : BENSON sortie uniquement
  p_benson   perif4.f itrctx.f

brigitte : BRIGITTE
  p_brigit   perbri.f itrbri.f
  itrbri.ins

gks_plot10_entree : METAFILE PLOT10 - GKS V3 (entrees possibles)
  p_gks   perifk.f itrctk.f
  chrsgk.f cursgk.f keyboard.ins f3d.ins

gks_plot10 : METAFILE PLOT10 GKS V3
  p_gks   perifm.f itrctx.f
  catagk.f me81gk.f sgral.f f3d.ins

gks_gral : PERIPHERIQUE UTILISANT GKSGRAL
  p_gks   perifq.f itrctq.f
  sgral.f key_board.ins f3d.ins

gks_gral_metafile : DEFINIR LES ACTIONS POUR UNE METAFILE (EN SORTIE) GKSGRAL
  p_gks   perifr.f itrctx.f
  sgral.f f3d.ins

gks_sun : GKS POUR SUN EN SORTIE
  p_gks   perifs.f itrcts.f
  wscfg.c getgks.f keyboard.ins f2c.h

hpgl : PERIPHERIQUE TABLE TRACANTE A COMMANDES HP-GL
  p_hp   perifp.f itrctx.f
  f3d.ins

ibm_gddm : IBM-GDDM ENVIRONMENT
  p_ibm   peribm.f itribm.f
  getibm.f key_board.ins

imprimante : IMPRIMANTE
  p_imprim    perif7.f itrctx.f
  pxl1g1.f

phigs_apollo : PHIGS POUR APOLLO EN SORTIE
  p_phigs   perphg.f itrphg.f
  create_pad_graphique.f getphigs.f keyboard.ins phigs.ins

postscript : POSTSCRIPT (LaserWriter) Version 2.07
  p_script   perifd.f itrctx.f
  cvreel.f ilaser.f inprfd.f spstg.f signat.f nextb.f psopts.f

silicon : SILICON GRAPHICS  (ENTREES POSSIBLES)
  p_silico   perfsg.f itrcsg.f
  hrdcps.f silicon.c getsilicon.f f2c.h key_board.ins

sun_pixrect : SUNVIEW PIXRECT (entrees possibles)
  p_sun   perif20.c itrct20.c
  key_board.h f2c.h

sun_core : SUNCORE    (entrees possibles)
  p_sun   perif6.f itrct6.f
  core_colmap.f core_draw.f core_error.f core_init.f core_term.f core_getxyc.f key_board.ins

tektronix_4014 : TEKTRONIX 4014 (generation directe du code)
  p_tektro      perif1.f itrct1.f
  and.f tkthli.f writek.f waitns.f gxytk4.f key_board.ins wriplo.f

tektronix_plotter : PLOTTER TEKTRONIX (quasi compatible 4014)
  p_tektro    perif9.f itrctx.f
  and.f tkthli.f writek.f wriplo.f

tektronix_plot10 : TEKTRONIX (logiciel PLOT 10) (entrees possibles)
  p_tektro   perifa.f itrcta.f
  and.f iascii.f keyboard.ins

tektronix_4107 : TEKTRONIX  4107 (entrees possibles)
  p_tektro   perife.f itrcte.f
  and.f convi.f convr.f convxy.f findnm.f tklign.f writek.f gxytk4.f key_board.ins

tektronix_4105 : TEKTRONIX 4105   (entrees possibles)
  p_tektro   perifn.f itrctn.f
  and.f tklign.f convxy.f writek.f waitns.f gxytk4.f key_board.ins

vax : VAXStation  sous UIS   (entrees possibles)
  p_vaxsta    perifw.f itrctw.f
  uis_getxyc.f button_ast.f cross_hair.f kb_ast.f key_board.ins

x11 : X_WINDOW VERSION 11 (entrees possibles)
  p_x11    perifx11.f itrctx11.f
  x11draw1car.f x11flinsrn.f getx11.f key_board.ins x11device.c f2c.h
