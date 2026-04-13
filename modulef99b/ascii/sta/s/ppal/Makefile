# Liste des objets ajoutes a l'edition de liens
# \(les objets du directory courant, y compris le cas echeant
# le programme principal\)
localo=*.o
#
# Par defaut, le programme principal est un executable predefini
# par \(dans le Makefile de\) Modulef
ppaldir=$(ms)/ppal
#
#######################################################################
#
# 1 - Creation dun executable a partir d\un programme principal
#     non predefini par Modulef et dont le source figure dans $\(ppaldir\)
#
# Suppression des dependances implicites \(.SUFFIXES\) et
# reinitialisation  et redefinition de la target par defaut \(.DEFAULT\)

.SUFFIXES:

.DEFAULT:

.DEFAULT: 
	 cd $(mi)
	 $(F77) $(F77FLAGS)  $(ppaldir)/$(ppal).f
	 $(LINK) -o $@ $(OBJS) $(CPPFLAGS)-lbatc -lbihm -lplma -lconw -lcomp -lmenw -lcont -lconv -lelnl -levol -ltrac -lcosd -lvisu -lbout -lflui -lcalc -lelas -lreso -lelcp -lemc2 -lmenu -lnop2 -lnop3 -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lnopo -lpoba -lresb -lvis3 -lresc -lsymo -lbnf3 -llang -laloc -llisp -lutsd -lft3d -lp_lalpha -lp_script -lp_x11 -lp_genera -lft3d -lu_alpha -lzzzz_mod -lutii -lblas_mod -lu_alpha $(STDLIB)
	 \rm -f $(mi)/$(ppal).o
#######################################################################
#
# 2 - Creation dun executable a partir d\un programme principal
# predefini par Modulef, c'est-a-dire figurant dans la liste :
#
$(mb)/aapb : $(ms)/ppal/aapb.f  $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/aapb.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/aapb.o 

$(mb)/adpnxx : $(ms)/ppal/adpnxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/adpnxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/adpnxx.o 

$(mb)/affnxx : $(ms)/ppal/affnxx.f  $(ml)/libconw.a $(ml)/libnop2.a $(ml)/libnopo.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/affnxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnop2 -lnopo -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/affnxx.o 

$(mb)/aidexx : $(ms)/ppal/aidexx.f  $(ml)/libconw.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/aidexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/aidexx.o 

$(mb)/aiguxx : $(ms)/ppal/aiguxx.f  $(ml)/libconw.a $(ml)/libnop2.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/aiguxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnop2 -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/aiguxx.o 

$(mb)/apn3xx : $(ms)/ppal/apn3xx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libnop2.a $(ml)/libnop3.a $(ml)/libnopo.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/apn3xx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lnop2 -lnop3 -lnopo -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/apn3xx.o 

$(mb)/apnoxx : $(ms)/ppal/apnoxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libnop2.a $(ml)/libnopo.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/apnoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lnop2 -lnopo -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/apnoxx.o 

$(mb)/apnoyy : $(ms)/ppal/apnoyy.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libnop2.a $(ml)/libnopo.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/apnoyy.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lnop2 -lnopo -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/apnoyy.o 

$(mb)/assaxx : $(ms)/ppal/assaxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/assaxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/assaxx.o 

$(mb)/assgxx : $(ms)/ppal/assgxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/assgxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/assgxx.o 

$(mb)/assmxx : $(ms)/ppal/assmxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/assmxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/assmxx.o 

$(mb)/bdisxx : $(ms)/ppal/bdisxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/bdisxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/bdisxx.o 

$(mb)/bsplxx : $(ms)/ppal/bsplxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/bsplxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/bsplxx.o 

$(mb)/cacoxx : $(ms)/ppal/cacoxx.f  $(ml)/libcomp.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libnop2.a $(ml)/libpiez.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libnopo.a $(ml)/libpoba.a $(ml)/libresb.a $(ml)/libresc.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/cacoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lcomp -lcosd -lflui -lelas -lreso -lelcp -lnop2 -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lnopo -lpoba -lresb -lresc -lutsd $(ZZZ2) $(F3D2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/cacoxx.o 

$(mb)/calc : $(ms)/ppal/calc.f  $(ml)/libcalc.a $(ml)/libemc2.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/calc.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lcalc -lemc2 -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/calc.o 

$(mb)/charxx : $(ms)/ppal/charxx.f  $(ml)/libconw.a $(ml)/libnop2.a $(ml)/libnop3.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/charxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnop2 -lnop3 -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/charxx.o 

$(mb)/cholxx : $(ms)/ppal/cholxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libresc.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/cholxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lreso -lresd -lresr -lresb -lresc -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/cholxx.o 

$(mb)/chorxx : $(ms)/ppal/chorxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libresc.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/chorxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lresb -lresc -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/chorxx.o 

$(mb)/chosxx : $(ms)/ppal/chosxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libresc.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/chosxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lreso -lresd -lresr -lresb -lresc -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/chosxx.o 

$(mb)/cobdxx : $(ms)/ppal/cobdxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/cobdxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/cobdxx.o 

$(mb)/cobvxx : $(ms)/ppal/cobvxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/cobvxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/cobvxx.o 

$(mb)/codexx : $(ms)/ppal/codexx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/codexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/codexx.o 

$(mb)/colixx : $(ms)/ppal/colixx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libnop3.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/colixx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lnop3 -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/colixx.o 

$(mb)/comaxx : $(ms)/ppal/comaxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/comaxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lflui -lelas -lelcp -lpiez -lther -lela2 -lela3 -lmagn -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/comaxx.o 

$(mb)/compxx : $(ms)/ppal/compxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/compxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/compxx.o 

$(mb)/cornxx : $(ms)/ppal/cornxx.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/cornxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/cornxx.o 

$(mb)/cosdxx : $(ms)/ppal/cosdxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/cosdxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/cosdxx.o 

$(mb)/cotaxx : $(ms)/ppal/cotaxx.f  $(ml)/libconw.a $(ml)/libflui.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/cotaxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lflui -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/cotaxx.o 

$(mb)/coupxx : $(ms)/ppal/coupxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libtrac.a $(ml)/libcosd.a $(ml)/libnopo.a $(ml)/libvis3.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/coupxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -ltrac -lcosd -lnopo -lvis3 -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/coupxx.o 

$(mb)/crouxx : $(ms)/ppal/crouxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/crouxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lreso -lresd -lresr -lresb -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/crouxx.o 

$(mb)/csntxx : $(ms)/ppal/csntxx.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/csntxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/csntxx.o 

$(mb)/ctytxx : $(ms)/ppal/ctytxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/ctytxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/ctytxx.o 

$(mb)/decieb : $(ms)/ppal/decieb.f  $(ml)/libsymo.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/decieb.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lsymo -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/decieb.o 

$(mb)/decomp : $(ms)/ppal/decomp.f  $(ml)/libvisu.a $(ml)/libelas.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libaloc.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/decomp.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lvisu -lelas -lnopo -lutsd -laloc $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/decomp.o 

$(mb)/defixx : $(ms)/ppal/defixx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/defixx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/defixx.o 

$(mb)/defnxx : $(ms)/ppal/defnxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/defnxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/defnxx.o 

$(mb)/dgraxx : $(ms)/ppal/dgraxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/dgraxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lresb -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/dgraxx.o 

$(mb)/dtrixx : $(ms)/ppal/dtrixx.f  $(ml)/libconw.a $(ml)/libnop3.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/dtrixx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnop3 -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/dtrixx.o 

$(mb)/edit_but : $(ms)/ppal/edit_but.f  $(ml)/libbout.a $(ml)/libcalc.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/edit_but.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lbout -lcalc $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/edit_but.o 

$(mb)/elapxx : $(ms)/ppal/elapxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libelnl.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libela2.a $(ml)/libresb.a $(ml)/libresc.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/elapxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lelnl -lreso -lresd -lresr -lela2 -lresb -lresc -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/elapxx.o 

$(mb)/elimxx : $(ms)/ppal/elimxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/elimxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/elimxx.o 

$(mb)/elnlxx : $(ms)/ppal/elnlxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libelnl.a $(ml)/libcosd.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libela3.a $(ml)/libresb.a $(ml)/libresc.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/elnlxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lelnl -lcosd -lreso -lresd -lresr -lela3 -lresb -lresc -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/elnlxx.o 

$(mb)/emc2 : $(ms)/ppal/emc2.f  $(ml)/libemc2.a $(ml)/libnopo.a $(ml)/libvis3.a $(F3D1) $(ml)/liblisp.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/emc2.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lemc2 -lnopo -lvis3 $(F3D2) -llisp -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/emc2.o 

$(mb)/emc2_gro : $(ms)/ppal/emc2_gro.f  $(ml)/libemc2.a $(ml)/libnopo.a $(ml)/libvis3.a $(F3D1) $(ml)/liblisp.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/emc2_gro.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lemc2 -lnopo -lvis3 $(F3D2) -llisp -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/emc2_gro.o 

$(mb)/emc2_pet : $(ms)/ppal/emc2_pet.f  $(ml)/libemc2.a $(ml)/libnopo.a $(ml)/libvis3.a $(F3D1) $(ml)/liblisp.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/emc2_pet.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lemc2 -lnopo -lvis3 $(F3D2) -llisp -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/emc2_pet.o 

$(mb)/evo2xx : $(ms)/ppal/evo2xx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libevol.a $(ml)/libreso.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/evo2xx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -levol -lreso -lresr -lresb -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/evo2xx.o 

$(mb)/evolxx : $(ms)/ppal/evolxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libevol.a $(ml)/libcosd.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libpoba.a $(ml)/libresb.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/evolxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -levol -lcosd -lelas -lreso -lelcp -lresd -lresr -lther -lela2 -lela3 -lmagn -lpoba -lresb -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/evolxx.o 

$(mb)/exreso : $(ms)/ppal/exreso.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/exreso.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lreso -lresd -lresr -lresb -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/exreso.o 

$(mb)/extae : $(ms)/ppal/extae.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/extae.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lflui -lelas -lelcp -lpiez -lther -lela2 -lela3 -lmagn -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/extae.o 

$(mb)/fluxxx : $(ms)/ppal/fluxxx.f  $(ml)/libconw.a $(ml)/libther.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/fluxxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lther -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/fluxxx.o 

$(mb)/foinxx : $(ms)/ppal/foinxx.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/foinxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/foinxx.o 

$(mb)/fomixx : $(ms)/ppal/fomixx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/fomixx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/fomixx.o 

$(mb)/fronxx : $(ms)/ppal/fronxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/fronxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/fronxx.o 

$(mb)/gausxx : $(ms)/ppal/gausxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/gausxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lreso -lresd -lresr -lresb -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/gausxx.o 

$(mb)/geodxx : $(ms)/ppal/geodxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/geodxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/geodxx.o 

$(mb)/geonxx : $(ms)/ppal/geonxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/geonxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/geonxx.o 

$(mb)/gibbxx : $(ms)/ppal/gibbxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/gibbxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/gibbxx.o 

$(mb)/gradxx : $(ms)/ppal/gradxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/gradxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/gradxx.o 

$(mb)/gyptis : $(ms)/ppal/gyptis.f  $(ml)/libcont.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/gyptis.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lcont -lcosd -lflui -lelas -lreso -lelcp -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/gyptis.o 

$(mb)/gyptxx : $(ms)/ppal/gyptxx.f  $(ml)/libconw.a $(ml)/libcont.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/gyptxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcont -lcosd -lflui -lelas -lreso -lelcp -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/gyptxx.o 

$(mb)/helpxx : $(ms)/ppal/helpxx.f  $(ml)/libsymo.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/helpxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lsymo -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/helpxx.o 

$(mb)/hookxx : $(ms)/ppal/hookxx.f  $(ml)/libconw.a $(ml)/libelas.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/hookxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lelas -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/hookxx.o 

$(mb)/imagxx : $(ms)/ppal/imagxx.f  $(ml)/libconw.a $(ml)/libcont.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/imagxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcont -lcosd -lflui -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/imagxx.o 

$(mb)/imatxx : $(ms)/ppal/imatxx.f  $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/imatxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/imatxx.o 

$(mb)/imbcxx : $(ms)/ppal/imbcxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libelcp.a $(ml)/libnop3.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/imbcxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lelcp -lnop3 -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/imbcxx.o 

$(mb)/imnoxx : $(ms)/ppal/imnoxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/imnoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/imnoxx.o 

$(mb)/impoxx : $(ms)/ppal/impoxx.f  $(ml)/libconw.a $(ml)/libpoba.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/impoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lpoba -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/impoxx.o 

$(mb)/impvxx : $(ms)/ppal/impvxx.f  $(ml)/libconw.a $(ml)/libpoba.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/impvxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lpoba -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/impvxx.o 

$(mb)/infoxx : $(ms)/ppal/infoxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/infoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/infoxx.o 

$(mb)/intexx : $(ms)/ppal/intexx.f  $(ml)/libconw.a $(ml)/libnop2.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/intexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnop2 -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/intexx.o 

$(mb)/invexx : $(ms)/ppal/invexx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/invexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/invexx.o 

$(mb)/isopxx : $(ms)/ppal/isopxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libtrac.a $(ml)/libnopo.a $(ml)/libvis3.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/isopxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -ltrac -lnopo -lvis3 -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/isopxx.o 

$(mb)/ma23xx : $(ms)/ppal/ma23xx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libnop3.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/ma23xx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lnop3 -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/ma23xx.o 

$(mb)/ma2dxx : $(ms)/ppal/ma2dxx.f  $(ml)/libconw.a $(ml)/libnop3.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/ma2dxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnop3 -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/ma2dxx.o 

$(mb)/maxdxx : $(ms)/ppal/maxdxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/maxdxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/maxdxx.o 

$(mb)/meta : $(ms)/ppal/meta.f 
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/meta.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) $(STDLIB) 
	rm -f $(mi)/meta.o 

$(mb)/meta1 : $(ms)/ppal/meta1.f  $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/meta1.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/meta1.o 

$(mb)/mod1xx : $(ms)/ppal/mod1xx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/mod1xx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/mod1xx.o 

$(mb)/modmxx : $(ms)/ppal/modmxx.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/modmxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/modmxx.o 

$(mb)/modnxx : $(ms)/ppal/modnxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/modnxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/modnxx.o 

$(mb)/nofoxx : $(ms)/ppal/nofoxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/nofoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/nofoxx.o 

$(mb)/nopgxx : $(ms)/ppal/nopgxx.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/nopgxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/nopgxx.o 

$(mb)/normxx : $(ms)/ppal/normxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/normxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lreso -lresd -lresr -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/normxx.o 

$(mb)/nskixx : $(ms)/ppal/nskixx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libflui.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/nskixx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lflui -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/nskixx.o 

$(mb)/nummxx : $(ms)/ppal/nummxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/nummxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/nummxx.o 

$(mb)/pobaxx : $(ms)/ppal/pobaxx.f  $(ml)/libpoba.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/pobaxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lpoba -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/pobaxx.o 

$(mb)/pobnxx : $(ms)/ppal/pobnxx.f  $(ml)/libpoba.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/pobnxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lpoba -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/pobnxx.o 

$(mb)/pobvxx : $(ms)/ppal/pobvxx.f  $(ml)/libpoba.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/pobvxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lpoba -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/pobvxx.o 

$(mb)/ppyg : $(ms)/ppal/ppyg.f  $(ml)/libvisu.a $(ml)/libbout.a $(ml)/libcalc.a $(ml)/libelas.a $(ml)/libemc2.a $(ml)/libnopo.a $(ml)/libvis3.a $(ml)/liblang.a $(ml)/libaloc.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/ppyg.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lvisu -lbout -lcalc -lelas -lemc2 -lnopo -lvis3 -llang -laloc $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/ppyg.o 

$(mb)/procat : $(ms)/ppal/procat.f  $(ml)/libsymo.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/procat.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lsymo -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/procat.o 

$(mb)/proimp : $(ms)/ppal/proimp.f  $(ml)/libsymo.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/proimp.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lsymo -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/proimp.o 

$(mb)/prsdom : $(ms)/ppal/prsdom.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libnopo.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/prsdom.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lflui -lelas -lreso -lelcp -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lnopo -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/prsdom.o 

$(mb)/qualxx : $(ms)/ppal/qualxx.f  $(ml)/libconv.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/qualxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconv -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/qualxx.o 

$(mb)/rec2xx : $(ms)/ppal/rec2xx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/rec2xx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/rec2xx.o 

$(mb)/recoxx : $(ms)/ppal/recoxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/recoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/recoxx.o 

$(mb)/refexx : $(ms)/ppal/refexx.f  $(ml)/libconw.a $(ml)/libmenw.a $(ml)/libtrac.a $(ml)/libmenu.a $(ml)/libnopo.a $(ml)/libvis3.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/refexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lmenw -ltrac -lmenu -lnopo -lvis3 -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/refexx.o 

$(mb)/refnxx : $(ms)/ppal/refnxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/refnxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/refnxx.o 

$(mb)/refpxx : $(ms)/ppal/refpxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/refpxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/refpxx.o 

$(mb)/rehpxx : $(ms)/ppal/rehpxx.f  $(ml)/libconw.a $(ml)/libela2.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/rehpxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lela2 -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/rehpxx.o 

$(mb)/remtxx : $(ms)/ppal/remtxx.f  $(ml)/libconw.a $(ml)/libther.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/remtxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lther -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/remtxx.o 

$(mb)/retrxx : $(ms)/ppal/retrxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/retrxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/retrxx.o 

$(mb)/sdcoxx : $(ms)/ppal/sdcoxx.f  $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/sdcoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/sdcoxx.o 

$(mb)/sdomvd : $(ms)/ppal/sdomvd.f  $(ml)/libconw.a $(ml)/libresd.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/sdomvd.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lresd -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/sdomvd.o 

$(mb)/sdomvr : $(ms)/ppal/sdomvr.f  $(ml)/libconw.a $(ml)/libreso.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/sdomvr.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lreso -lresr -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/sdomvr.o 

$(mb)/strexx : $(ms)/ppal/strexx.f  $(ml)/libconw.a $(ml)/libelas.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/strexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lelas -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/strexx.o 

$(mb)/syfxxx : $(ms)/ppal/syfxxx.f  $(ml)/libconw.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/syfxxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lreso -lresd -lresr -lresb -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/syfxxx.o 

$(mb)/symaxx : $(ms)/ppal/symaxx.f  $(ml)/libconw.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/symaxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lresd -lresr -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/symaxx.o 

$(mb)/symbxx : $(ms)/ppal/symbxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/symbxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/symbxx.o 

$(mb)/syprxx : $(ms)/ppal/syprxx.f  $(ml)/libconw.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libnopo.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/syprxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcosd -lflui -lelas -lreso -lelcp -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lnopo -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/syprxx.o 

$(mb)/sypsxx : $(ms)/ppal/sypsxx.f  $(ml)/libconw.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/sypsxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lreso -lresd -lresr -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/sypsxx.o 

$(mb)/syrexx : $(ms)/ppal/syrexx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/syrexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/syrexx.o 

$(mb)/tenexx : $(ms)/ppal/tenexx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libelas.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/tenexx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lelas -lelcp -lpiez -lther -lela2 -lela3 -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/tenexx.o 

$(mb)/testxx : $(ms)/ppal/testxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libpoba.a $(ml)/libresb.a $(ml)/libresc.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/testxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lflui -lelas -lreso -lelcp -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lpoba -lresb -lresc -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/testxx.o 

$(mb)/thecxx : $(ms)/ppal/thecxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libelas.a $(ml)/libelcp.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/thecxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lelas -lelcp -lther -lela2 -lela3 -lmagn -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/thecxx.o 

$(mb)/thelxx : $(ms)/ppal/thelxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libelas.a $(ml)/libelcp.a $(ml)/libpiez.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/thelxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lelas -lelcp -lpiez -lther -lela2 -lela3 -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/thelxx.o 

$(mb)/thevxx : $(ms)/ppal/thevxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libcosd.a $(ml)/libelas.a $(ml)/libelcp.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libpoba.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/thevxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lcosd -lelas -lelcp -lther -lela2 -lela3 -lmagn -lpoba -lutsd $(ZZZ2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/thevxx.o 

$(mb)/tn2dxx : $(ms)/ppal/tn2dxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libnop3.a $(ml)/libutsd.a $(ZZZ1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/tn2dxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lnop3 -lutsd $(ZZZ2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/tn2dxx.o 

$(mb)/toutxx : $(ms)/ppal/toutxx.f  $(ml)/libconw.a $(ml)/libcont.a $(ml)/libconv.a $(ml)/libelnl.a $(ml)/libevol.a $(ml)/libtrac.a $(ml)/libcosd.a $(ml)/libflui.a $(ml)/libelas.a $(ml)/libreso.a $(ml)/libelcp.a $(ml)/libnop2.a $(ml)/libnop3.a $(ml)/libpiez.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libther.a $(ml)/libela2.a $(ml)/libela3.a $(ml)/libmagn.a $(ml)/libnopo.a $(ml)/libpoba.a $(ml)/libresb.a $(ml)/libvis3.a $(ml)/libresc.a $(ml)/libsymo.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/toutxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lcont -lconv -lelnl -levol -ltrac -lcosd -lflui -lelas -lreso -lelcp -lnop2 -lnop3 -lpiez -lresd -lresr -lther -lela2 -lela3 -lmagn -lnopo -lpoba -lresb -lvis3 -lresc -lsymo -lutsd $(ZZZ2) $(F3D2) -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/toutxx.o 

$(mb)/tracxx : $(ms)/ppal/tracxx.f  $(ml)/libconw.a $(ml)/libtrac.a $(ml)/libvis3.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/tracxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -ltrac -lvis3 $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/tracxx.o 

$(mb)/trc3xx : $(ms)/ppal/trc3xx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libtrac.a $(ml)/libcosd.a $(ml)/libvis3.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/trc3xx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -ltrac -lcosd -lvis3 -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/trc3xx.o 

$(mb)/trcoxx : $(ms)/ppal/trcoxx.f  $(ml)/libconw.a $(ml)/libnopo.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/trcoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lnopo -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/trcoxx.o 

$(mb)/trmcxx : $(ms)/ppal/trmcxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libtrac.a $(ml)/libcosd.a $(ml)/libvis3.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/trmcxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -ltrac -lcosd -lvis3 -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/trmcxx.o 

$(mb)/trnoxx : $(ms)/ppal/trnoxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libtrac.a $(ml)/libcosd.a $(ml)/libnopo.a $(ml)/libvis3.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/trnoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -ltrac -lcosd -lnopo -lvis3 -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/trnoxx.o 

$(mb)/trpoxx : $(ms)/ppal/trpoxx.f  $(ml)/libconw.a $(ml)/libtrac.a $(ml)/libnopo.a $(ml)/libvis3.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/trpoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -ltrac -lnopo -lvis3 $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/trpoxx.o 

$(mb)/trprxx : $(ms)/ppal/trprxx.f  $(ml)/libconw.a $(ml)/libtrac.a $(ml)/libvis3.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/trprxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -ltrac -lvis3 -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/trprxx.o 

$(mb)/trstxx : $(ms)/ppal/trstxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libtrac.a $(ml)/libelas.a $(ml)/libvis3.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/trstxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -ltrac -lelas -lvis3 -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/trstxx.o 

$(mb)/unioxx : $(ms)/ppal/unioxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/unioxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/unioxx.o 

$(mb)/valpxx : $(ms)/ppal/valpxx.f  $(ml)/libconw.a $(ml)/libconv.a $(ml)/libreso.a $(ml)/libresd.a $(ml)/libresr.a $(ml)/libresb.a $(ml)/libutsd.a $(ml)/libutii.a $(BLAS1) $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/valpxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lconv -lreso -lresd -lresr -lresb -lutsd -lutii $(BLAS2) -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/valpxx.o 

$(mb)/vicoxx : $(ms)/ppal/vicoxx.f  $(ml)/libcomp.a $(ml)/libtrac.a $(ml)/libelas.a $(ml)/libvis3.a $(ml)/libutsd.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/vicoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lcomp -ltrac -lelas -lvis3 -lutsd $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/vicoxx.o 

$(mb)/vis3xx : $(ms)/ppal/vis3xx.f  $(ml)/libconw.a $(ml)/libvis3.a $(ml)/libutsd.a $(ZZZ1) $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/vis3xx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lvis3 -lutsd $(ZZZ2) $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/vis3xx.o 

$(mb)/visu : $(ms)/ppal/visu.f  $(ml)/libvisu.a $(ml)/libbout.a $(ml)/libcalc.a $(ml)/libelas.a $(ml)/libemc2.a $(ml)/libnopo.a $(ml)/libvis3.a $(ml)/liblang.a $(ml)/libaloc.a $(F3D1) $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/visu.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lvisu -lbout -lcalc -lelas -lemc2 -lnopo -lvis3 -llang -laloc $(F3D2) -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/visu.o 

$(mb)/vvdsxx : $(ms)/ppal/vvdsxx.f  $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/vvdsxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/vvdsxx.o 

$(mb)/wrnoxx : $(ms)/ppal/wrnoxx.f  $(ml)/libconw.a $(ml)/libutsd.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/wrnoxx.f 
	$(LINK) -o $@ $(OBJS) $(CPPFLAGS) -lconw -lutsd -lutii -l$(UTIL) $(STDLIB) 
	rm -f $(mi)/wrnoxx.o 

