#
#
####################################################################################################
#                                    MAKEFILE                                                      #
####################################################################################################
#
ZZ=$(MR)/$(MM)/$(MV)/lib/libzzzz_mod.a
BB=$(MR)/$(MM)/$(MV)/lib/libblas_mod.a
#-------------
dir=$(MR)/make
#-------------
ms=$(MR)/ascii/$(MV)/s
ml=$(MR)/$(MM)/$(MV)/lib
mi=$(dir)/Install$(MM)
mb=$(MR)/$(MM)/$(MV)/bin
includes=$(ms)/include
bibli_local=$(UTIL) $(FF3D) 
trad_bibli_local=trad_$(UTIL) trad_$(FF3D) 
trad_o_bibli_local=trad_o_$(UTIL) trad_o_$(FF3D) 
#-----------
Dir_Binaires=$(MR)/$(MM) $(MR)/$(MM)/$(MV) $(MR)/$(MM)/$(MV)/etc $(MR)/$(MM)/$(MV)/lib $(MR)/$(MM)/$(MV)/bin $(MR)/$(MM)/com.util
bibli=aloc batc bihm blas_mod bnf3 bout calc comp cont conv conw cosd \
ela2 ela3 elas elcp elnl emc2 evol f3d_plus flui ft3d lang lisp magn \
menu menw nop2 nop3 nopo p_apollo p_benson p_brigit p_genera \
p_gks p_hp p_ibm p_imprim \
p_mod p_phigs p_script p_silico p_sun p_tektro \
p_vaxsta p_x11 piez plma poba ppad ppal resb resc resd reso resr symo tesd \
ther trac utii u_mod utsd vis3 visu zzzz_mod  $(bibli_local)

trad_bibli=trad_aloc trad_batc trad_bihm trad_blas_mod trad_bnf3 \
trad_bout trad_calc trad_comp trad_cont trad_conv trad_conw \
trad_cosd trad_ela2 trad_ela3 trad_elas trad_elcp trad_elnl \
trad_emc2 trad_evol trad_f3d_plus trad_flui trad_ft3d trad_gram \
trad_include \
trad_lang trad_lisp trad_magn trad_menu trad_menw trad_nop2 trad_nop3 \
trad_nopo trad_p_apollo trad_p_benson trad_p_brigit trad_p_genera \
trad_p_gks trad_p_hp trad_p_ibm trad_p_imprim trad_p_mod \
trad_p_phigs trad_p_script trad_p_silico trad_p_sun trad_p_tektro \
trad_p_vaxsta trad_p_x11 trad_piez trad_plma trad_poba trad_ppad \
trad_ppal trad_resb trad_resc trad_resd trad_reso trad_resr \
trad_symo trad_tesd trad_ther trad_trac trad_utii trad_u_mod \
trad_utsd trad_vis3 trad_visu trad_zzzz_mod trad_test  \
$(trad_bibli_local)

trad_o_bibli=trad_o_aloc trad_o_batc trad_o_bihm trad_o_blas_mod trad_o_bnf3 \
trad_o_bout trad_o_calc trad_o_comp trad_o_cont trad_o_conv trad_o_conw \
trad_o_cosd trad_o_ela2 trad_o_ela3 trad_o_elas trad_o_elcp trad_o_elnl \
trad_o_emc2 trad_o_evol trad_o_f3d_plus trad_o_flui trad_o_ft3d \
trad_o_gram trad_o_include trad_o_lang \
trad_o_lisp trad_o_magn trad_o_menu trad_o_menw trad_o_nop2 trad_o_nop3 \
trad_o_nopo trad_o_p_apollo trad_o_p_benson trad_o_p_brigit trad_o_p_genera \
trad_o_p_gks trad_o_p_hp trad_o_p_ibm trad_o_p_imprim trad_o_p_mod \
trad_o_p_phigs trad_o_p_script trad_o_p_silico trad_o_p_sun trad_o_p_tektro \
trad_o_p_vaxsta trad_o_p_x11 trad_o_piez trad_o_plma trad_o_poba trad_o_ppad \
trad_o_ppal trad_o_resb trad_o_resc trad_o_resd trad_o_reso trad_o_resr \
trad_o_symo trad_o_tesd trad_o_ther trad_o_trac trad_o_utii trad_o_u_mod \
trad_o_utsd trad_o_vis3  trad_o_visu trad_o_zzzz_mod trad_o_test \
$(trad_o_bibli_local)

executables=PP_aapb PP_adpnxx PP_affnxx PP_aidexx PP_aiguxx PP_apn3xx PP_apnoxx \
PP_apnoyy PP_assaxx PP_assgxx PP_assmxx PP_bdisxx PP_bsplxx PP_cacoxx PP_calc \
PP_charxx PP_cholxx PP_chorxx PP_chosxx PP_cobdxx PP_cobvxx PP_codexx PP_colixx \
PP_comaxx PP_compxx PP_cornxx PP_cosdxx PP_cotaxx PP_coupxx PP_crouxx PP_csntxx \
PP_ctytxx PP_decieb PP_decomp PP_defixx PP_defnxx PP_dgraxx PP_dtrixx PP_edit_but \
PP_elapxx PP_elimxx PP_elnlxx PP_emc2 PP_emc2_gros PP_emc2_petit PP_evo2xx \
PP_evolxx PP_exreso PP_extae PP_fluxxx PP_foinxx PP_fomixx PP_fronxx PP_gausxx \
PP_geodxx PP_geonxx PP_gibbxx PP_gradxx PP_gyptis PP_gyptxx PP_helpxx PP_hookxx \
PP_imagxx PP_imatxx PP_imbcxx PP_imnoxx PP_impvxx PP_impoxx PP_infoxx PP_intexx \
PP_invexx PP_isopxx PP_ma23xx PP_ma2dxx PP_maxdxx PP_meta PP_meta1 PP_mod1xx \
PP_modmxx PP_modnxx PP_nofoxx PP_nopgxx PP_normxx PP_nskixx PP_nummxx PP_pobaxx \
PP_pobvxx PP_procat PP_proimp PP_prsdom PP_qualxx PP_rec2xx PP_recoxx PP_refexx \
PP_refnxx PP_refpxx PP_rehpxx PP_remtxx PP_retrxx PP_sdcoxx PP_sdomvd PP_sdomvr \
PP_strexx PP_syfxxx PP_symaxx PP_symbxx PP_syprxx PP_sypsxx PP_syrexx PP_testxx \
PP_thecxx PP_thelxx PP_thevxx PP_tn2dxx PP_toutxx PP_tracxx PP_trc3xx PP_trcoxx \
PP_trmcxx PP_trnoxx PP_trpoxx PP_trprxx PP_trstxx PP_unioxx PP_valpxx PP_vicoxx \
PP_vis3xx PP_visu PP_vvdsxx PP_wrnoxx 


test=PP_d4caxx PP_d4coxx PP_d4noxx PP_d4arxx PP_d4aaxx PP_d4rexx PP_d5caxx \
PP_d5coxx PP_d5noxx PP_d5rexx PP_d5stxx PP_d6caxx \
PP_d6noxx PP_d6nsxx PP_d8test PP_mesh PP_solve PP_stfld PP_testme

Install: verification $(mi) $(Dir_Binaires) clean peripherique traduction librairies executables gestion

cleantrad: verification 
	-chmod u+w $(ms)/* $(ms)/*/Makefile
	-find $(ms) -name '*.ftn' -exec chmod u+w {} \;
	-find $(ms) -name '*.original' -exec chmod u+w {} \;
	\rm -f $(ms)/*/Makefile 
	\rm -fr $(dir)/Install$MM/trad 
	-find $(ms) -name '*.ftn' -exec \rm -f  {} \;
	-find $(ms) -name '*.original' -exec  \rm -f  {} \;
	-chmod u-w $(ms)/* 

clean: verification 
	-chmod u+w $(ms)/* $(ms)/*/Makefile
	\rm -f $(ms)/*/Makefile
	-chmod u-w $(ms)/* 

veryclean: verification clean cleantrad
	\rm -rf $(MR)/$(MM) 

plusw:verification 
	-find $(ms) -name '*' -exec chmod u+w {} \;
moinsw:verification 
	-find $(ms) -name '*' -exec chmod u-w {} \;


verification:
	@if [  -z '$(MR)' ] ;\
	 then echo La variable MR n\'est pas initialisee dans le fichier Makefile;\
	      echo Elle doit avoir pour valeur `cd .. ; pwd` ; exit 1 ;\
	 else exit 0 ;fi
	@if [  -d '$(MR)/.' ] ; then :;\
	 else echo  $(MR) n\'est pas un directory ; exit 1 ;fi
	@if [  -d '$(ms)/.' ] ; then :;\
	 else echo  $(ms) n\'est pas un directory ; exit 1 ;fi
	@if [  -z '$(MM)'   ] ;\
         then echo la variable '$$(MM)' n\'est pas definie ;\
         else exit 0 ; fi
clean_periph:
	if [ -d  $(ms)/p_l$(MM )] ;\
        then \rm -fr $(MR)/ascii/$(MV)/s/p_l$(MM) ; fi


$(Dir_Binaires):
	mkdir $@

# Selection des peripheriques graphique
# -------------------------------------

peripherique:$(dir)/Install$(MM) $(ms)/p_l$(MM) $(ms)/p_l$(MM)/data_f3d.ins $(ms)/p_l$(MM)/perfgn.f  $(ms)/p_l$(MM)/itrctg.f

$(ms)/p_l$(MM)/perfgn.f:$(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph
	-chmod u+rw $(ms)/p_l$(MM) $@
	<$(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph -perfgn > $@
	-chmod u-w $(ms)/p_l$(MM) $@

$(ms)/p_l$(MM)/itrctg.f:$(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph
	-chmod u+rw $(ms)/p_l$(MM) $@
	<$(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph -itrctg > $@
	-chmod u-w $(ms)/p_l$(MM) $@

$(ms)/p_l$(MM):
	mkdir $@

$(ms)/p_l$(MM)/data_f3d.ins:
	cd $(ms)/p_l$(MM) ; chmod u+w .  ;\
        ln -s ../include/data_f3d.ins . ; chmod  u-w .

$(dir)/Install$(MM)/periph:$(dir)/periph.c
	(cd $(dir)/Install$(MM);ln -s ../periph.c  .)
	$(CC) -o $@ $(dir)/periph.c

# Traduction en anglais des format d'impressions dans les sources
# ---------------------------------------------------------------

traduction:$(MR)/$(MM)/$(MV)/etc/liblist
	@if [ -z "$(LANGUAGE)" ] ;\
         then : ; else make $(trad_bibli) ;\
        fi
$(trad_bibli):$(dir)/Install$(MM)/babel $(dir)/Install$(MM)/trad
	@\rm -f $(dir)/Install$(MM)/trad/$@.out
	@if [ -n "$(LANGUAGE)" ] ;\
	then \
          $(dir)/traduction.sh trad $(MR) $(MV) $(LANGUAGE) $(MM) $@  1> $(dir)/Install$(MM)/trad/$@.out 2>&1  ;\
          if [ -s $(dir)/Install$(MM)/trad/$@.out ] ;\
          then \
             if [ "$(LANGUAGE)" = "F" -o "$(LANGUAGE)" = "FR" ] ;\
             then echo "Pb de traduction - consultez le fichier $(dir)/Install$(MM)/trad/$@.out" ;\
             else echo "Problem of translation - see the file $(dir)/Install$(MM)/trad/$@.out" ;\
             fi ;\
             exit 0 ;\
          else \rm -f $(dir)/Install$(MM)/trad/$@.out ;\
               echo "$@ is up to date" ;\
               exit 0 ;\
          fi ;\
        else exit 0 ;fi 

traduction_origine:
	@if [ -n "$(LANGUAGE)" ] ;\
         then make $(trad_o_bibli) ;\
        fi

$(trad_o_bibli):
	$(dir)/traduction.sh ori $(MR) $(MV) $(LANGUAGE) $(MM) $@  

$(dir)/Install$(MM)/babel:$(dir)/babel.c
	$(CC) -o $@ $(dir)/babel.c

$(dir)/Install$(MM)/trad:
	@mkdir trad

# Compilation des sources
# -----------------------
librairies:$(Dir_Binaires) $(MR)/$(MM)/$(MV)/etc/liblist $(LibList) FORCE
	for i in `cat $(MR)/$(MM)/$(MV)/etc/liblist | sort -u `; do\
             $(MAKE)  $$i ;\
        done

$(MR)/$(MM)/$(MV)/etc/liblist:$(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph $(Dir_Binaires) 
	@$(dir)/liblist.sh $@ $(MM) $(ms) $(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph $(BLAS)

$(dir)/Install$(MM)/periphin.in:
	@echo -----------------------------------------------------------------
	@cp $(dir)/periphin.mod $@
	@echo Selectionnez dans le fichier $@ 
	@echo les peripheriques graphiques
	@echo \(par defaut X11 et postscript\)
	@echo Pour poursuivre l\'installation tapez make
	@echo ----------------------------------------------------------------- 
	@echo
	exit 1

$(bibli):verification
	-chmod  u+rw $(ms)/$@ $(ms)/$@/Ma*
	-$(dir)/test_makelib.sh $(ms)/$@/Makefile $(MAXSUB) $(ms)/$@
	$(MAKE) MakeMakefile lib=$@ 
	cd $(ms)/$@ ;\
	$(MAKE) -i -f $(ms)/$@/Makefile\
               CompileDir=$(dir)/Install$(MM)/$@ \
               sourceDir=$(ms)/$@ \
               output=$(dir)/Install$(MM)/output_compil \
               ListErr=$(dir)/Install$(MM)/erreur_compil \
               ms=$(ms) \
               MR=$(MR) MM=$(MM) MV=$(MV) \
               dir=$(MR)/make \
               CC="$(CC)" CIFLAGS="$(CIFLAGS)" CCFLAGS="$(CCFLAGS)" \
               F77="$(F77)" F77FLAGS="$(F77FLAGS)" \
               AR="$(AR)" ARFLAGS="$(ARFLAGS)" \
               RANLIB="$(RANLIB)" \
               LIB="$(MR)/$(MM)/$(MV)/lib/lib$@.a"
	-chmod u-w $(ms)/$@ $(ms)/$@/Ma*

MakeMakefile:$(ms)/$(lib)/Makefile

$(ms)/$(lib)/Makefile: $(dir)/makeMakefile0
	\rm -f $(ms)/$(lib)/Makefil*
	$(dir)/makeMakefile0 $(lib) $(dir)/Install$(MM) $(dir) $(ms) $@ $(MAXSUB) $(TYPEMAKE)


# Edition de liens
# ----------------
executables: verification $(mb)/proimp $(PPAL) $(test) POBA POBV env update_mdlib

$(mb)/procat: $(ml)/libsymo.a $(ml)/libutii.a $(ml)/lib$(UTIL).a 
	cd $(mi) ; $(F77) $(F77FLAGS) $(ms)/ppal/procat.f ;\
	$(LINK) -o $@ procat.o $(CPPFLAGS) -lsymo -lutii -l$(UTIL) $(STDLIB) 
	\rm -f $(mi)/procat.o

$(MR)/$(MM)/$(MV)/etc/proc.direct: $(ms)/ppad/symd.d  $(mb)/procat
	\rm -f $@ 
	( export MR ; MR=$(MR)  ;\
          export MM ; MM=$(MM)  ;\
          export MV ; MV=$(MV)  ;\
          if [ -z "$(USER)" ] ; then export USER ; USER=modulef ; fi ;\
          $(mb)/procat)

$(mb)/proimp: $(MR)/$(MM)/$(MV)/etc/proc.direct $(ml)/libsymo.a $(ml)/libutii.a $(ml)/lib$(UTIL).a
	cd $(mi) ;  $(F77) $(F77FLAGS)  $(ms)/ppal/proimp.f ;\
	$(LINK) -o $@ proimp.o  $(CPPFLAGS) -lsymo -lutii -l$(UTIL) $(STDLIB)
	\rm -f $(mi)/proimp.o

$(ms)/ppal/Makefile: $(dir)/Listppal.depend $(MR)/$(MM)/$(MV)/etc/liblist
	-chmod u+rw $(ms)/ppal $@ ; \rm -f $@
	$(dir)/Creatmakeppal.default  $(MR)/$(MM)/$(MV)/etc/liblist >$@
	awk -f $(dir)/Creatmakeppal.awk $(dir)/Listppal.depend >> $@
	-chmod u-w $(ms)/ppal $@

$(dir)/Listppal.depend: $(mb)/proimp $(MR)/$(MM)/$(MV)/etc/proc.direct
	$(dir)/ListBib.ppal $(mb) $(dir) $(MAJMIN) $(MR) $(MM) $(MV) > $@

$(ms)/test/Makefile: $(dir)/Listtest.depend
	-chmod u+rw $(ms)/test $@ ; \rm -f $@
	awk -f $(dir)/Creatmaketest.awk $(dir)/Listtest.depend > $@
	-chmod u-w $(ms)/test $@

$(dir)/Listtest.depend: $(mb)/proimp $(MR)/$(MM)/$(MV)/etc/proc.direct
	$(dir)/ListBib.test $(mb) $(dir) $(MAJMIN)  $(MR) $(MM) $(MV) > $@

$(dir)/Install$(MM)/List_f3d1: $(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph 
	$(dir)/Creatficf3d.sh  $(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph lib > $@ 

$(dir)/Install$(MM)/List_f3d2: $(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph 
	$(dir)/Creatficf3d.sh  $(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph -l > $@ 
 
tout:$(executables)
$(executables): $(ms)/ppal/Makefile $(dir)/Install$(MM)/List_f3d1 $(dir)/Install$(MM)/List_f3d2
	$(dir)/inc_files.sh $(mi)/ppal $(ms)/include 
	cd $(mi)/ppal ;\
	$(MAKE) -i -f $(ms)/ppal/Makefile $(mb)/`echo $@ | sed -e 's/PP_//'` \
        OBJS="$(dir)/Install$(MM)/ppal/`echo $@ | sed -e 's/PP_//'`.o" \
	F77="$(F77)" F77FLAGS="$(F77FLAGS)" \
	LINK="$(LINK)" STDLIB="$(STDLIB)" \
	CPPFLAGS="$(CPPFLAGS)" \
        ppal="`echo $@ | sed -e 's/PP_//'`" \
	MM="$(MM)" \
	F3D1="`cat $(dir)/Install$(MM)/List_f3d1`" F3D2="`cat $(dir)/Install$(MM)/List_f3d2`" \
	ZZZ1="`if [ $(ZZZZ) = zzzz_mod ] ; then echo $(ZZ) ; fi`" \
	ZZZ2=$(ZZZZ:zzzz_mod=-lzzzz_mod) \
	BLAS1="`if [ $(BLAS) = blas_mod ] ; then echo $(BB) ; fi`" \
	BLAS2=$(BLAS:blas_mod=-lblas_mod) \
	UTIL=$(UTIL) \
	ml="$(ml)" ms="$(ms)" mi="$(mi)/ppal" mb="$(mb)"
	-cd $(mi)/ppal ; \rm -f *


TEST:$(test)
$(test): $(ms)/test/Makefile $(dir)/Install$(MM)/List_f3d1 $(dir)/Install$(MM)/List_f3d2
	$(MAKE) -i -f $(ms)/test/Makefile $(mb)/`echo $@ | sed -e 's/PP_//'` \
	F77="$(F77)" F77FLAGS="$(F77FLAGS)" \
	LINK="$(LINK)" STDLIB="$(STDLIB)" \
	CPPFLAGS="$(CPPFLAGS)" \
	MM="$(MM)" \
	F3D1="`cat $(dir)/Install$(MM)/List_f3d1`" F3D2="`cat $(dir)/Install$(MM)/List_f3d2`" \
	ZZZ1="`if [ $(ZZZZ) = zzzz_mod ] ; then echo $(ZZ) ; fi`" \
	ZZZ2=$(ZZZZ:zzzz_mod=-lzzzz_mod) \
	BLAS1="`if [ $(BLAS) = blas_mod ] ; then echo $(BB) ; fi`" \
	BLAS2=$(BLAS:blas_mod=-lblas_mod) \
	UTIL=$(UTIL) \
	ml="$(ml)" ms="$(ms)" mi="$(mi)" mb="$(mb)"

# Remise a jour - modification des choix graphiques
# -------------------------------------------------
graphique:$(Dir_Binaires) peripherique choix

choix: $(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph
	$(dir)/Creatficf3d.sh $(dir)/Install$(MM)/periphin.in $(dir)/Install$(MM)/periph -graph > $(dir)/Install$(MM)/List_f3d3
	make -f $(dir)/Install$(MM)/Makefile choix2 \
            MM=$(MM) \
            choix_perif="`cat $(dir)/Install$(MM)/List_f3d3`"

choix2:$(choix_perif)
                                           

# Creation des fichiers en acces direct poba.direct pobv.direct
# -------------------------------------------------------------
POBA:PP_pobaxx $(MR)/$(MM)/$(MV)/etc/poba.direct

$(MR)/$(MM)/$(MV)/etc/poba.direct:$(ms)/ppad/poba.d 
	@\rm -f $@ 
	USER=$${USER:-modulef} ;export USER; \
          (echo "'$?'" ; echo "'$@'") | $(mb)/pobaxx > $(dir)/Install$(MM)/poba.out
	if [  -f $@ ] ;then exit 0; else exit 1; fi
	@echo ""
	@echo "Les sorties de pobaxx sont dans $(dir)/Install$(MM)/poba.out"
	@echo "Voici les 30 dernieres lignes de ce fichier :"
	@echo ""
	@tail -30 $(dir)/Install$(MM)/poba.out

POBV:PP_pobvxx $(MR)/$(MM)/$(MV)/etc/pobv.direct

$(MR)/$(MM)/$(MV)/etc/pobv.direct:$(ms)/ppad/pobv.d 
	@\rm -f $@ 
	USER=$${USER:-modulef} ;export USER; \
	  (echo "'$?'" ; echo "'$@'" ) |$(mb)/pobvxx > $(dir)/Install$(MM)/pobv.out
	if [  -f $@ ] ;then exit 0; else exit 1; fi
	@echo ""
	@echo "Les sorties de pobvxx sont dans $(dir)/Install$(MM)/pobv.out"
	@echo "Voici les 30 dernieres lignes de ce fichier :"
	@echo ""
	@tail -30 $(dir)/Install$(MM)/pobv.out
	

FORCE:
# pour force l'execution d'une regle rm 

#  Commande utile aux commandes de gestion
#  - -------------------------------------

gestion: $(MR)/$(MM)/com.util/reponse $(MR)/$(MM)/$(MV)/etc/sourcelist

# Creer le programme executable reponse
$(MR)/$(MM)/com.util/reponse:$(MR)/ascii/com.util/s/reponse.c $(MR)/$(MM)/com.util
	$(CC) -o $@  $(MR)/ascii/com.util/s/reponse.c

$(MR)/$(MM)/$(MV)/etc/sourcelist:$(MR)/$(MM)/$(MV)/etc/liblist
	$(MR)/ascii/com.util/sourcelist.sh  $(MR) $(MM) $(MV)  $@
 


env:GEN_ENVSH GEN_ENVCSH 

GEN_ENVSH :
	-rm -f $(MR)/$(MM)/env_sh
	(echo '#  MR = racine de modulef ; MM type machine ; ms source sta ; me source exp';\
        echo '# MdPATH a ajoute a $$PATH';\
        echo 'MM=$(MM) ; export MM ' ;\
        echo 'ms=$$MR/ascii/sta/s ; export ms'  ;\
        echo 'mb=$$MR/ascii/com.util ; export mb'  ;\
        echo LINK="\"$(LINK)\" ; export LINK"  ;\
        echo LINKG="\"$(LINK)\" ; export LINKG"  ;\
        echo F77="\"$(F77)\" ; export F77"  ;\
        echo F77FLAGSO="\"$(F77FLAGS)\" ; export F77FLAGSO " ;\
        echo F77FLAGSG="\"$(F77FLAGS)\" ; export F77FLAGSG " ;\
        echo CC="\"$(CC)\" ; export CC"  ;\
        echo CCFLAGSG="\"$(CCFLAGS)\" ; export CCFLAGSG " ;\
        echo CCFLAGSO="\"$(CCFLAGS)\" ; export CCFLAGSO " ;\
        echo MDLIB='$$MR/$$MM/sta/lib ; export MDLIB '  ;\
        echo 'MdPATH=$$MR/$$MM/sta/bin:$$MR/$$MM/com.util/bin:$$mb'  ;\
        echo STDLIB="\"$(std_lib)\" ; export STDLIB " \
        )  | tee $(MR)/$(MM)/env_sh
	chmod a=rx $(MR)/$(MM)/env_sh
GEN_ENVCSH :
	-rm -f $(MR)/$(MM)/env_csh
	(echo setenv MM  $(MM) ;\
        echo setenv  ms  '$$MR/ascii/sta/s';\
        echo setenv  mb  '$$MR/ascii/com.util' ;\
        echo setenv LINK   "\"$(LINK)\"" ;\
        echo setenv LINKG  "\"$(LINK)\"" ;\
        echo setenv F77   "\"$(F77)\"" ;\
        echo setenv CC   "\"$(CC)\"" ;\
        echo setenv F77FLAGSO  "\"$(F77FLAGS)\"" ;\
        echo setenv F77FLAGSG   "\"$(F77FLAGS)\"" ;\
        echo setenv CCFLAGSO   "\"$(CCFLAGS)\"" ;\
        echo setenv CCFLAGSG   "\"$(CCFLAGS)\"" ;\
        echo setenv MDLIB '$$MR/$$MM/sta/lib' ;\
        echo set 'Mdpath=($$MR/$$MM/sta/bin $$MR/$$MM/com/bin $$mb)' ;\
        echo setenv STDLIB   "\"$(std_lib)\"" \
        ) |sed 's/!/\\!/' | tee $(MR)/$(MM)/env_csh
	chmod a=rx $(MR)/$(MM)/env_csh


update_mdlib :
	-chmod 744 $(MR)/$(MM)/$(MV)/lib/*.boutons
	-chmod 744 $(MR)/$(MM)/$(MV)/lib/*.boutons_GB
	-chmod 744 $(MR)/$(MM)/$(MV)/lib/*.menus
	-chmod 744 $(MR)/$(MM)/$(MV)/lib/*.help
	-cp $(includes)/*.boutons   $(MR)/$(MM)/$(MV)/lib
	-cp $(includes)/*.boutons_GB  $(MR)/$(MM)/$(MV)/lib
	-cp $(includes)/*.menus $(MR)/$(MM)/$(MV)/lib
	-cp $(ms)/ppad/*.help  $(MR)/$(MM)/$(MV)/lib
	-chmod 444 $(MR)/$(MM)/$(MV)/lib/*.boutons
	-chmod 444 $(MR)/$(MM)/$(MV)/lib/*.boutons_GB
	-chmod 444 $(MR)/$(MM)/$(MV)/lib/*.menus
	-chmod 444 $(MR)/$(MM)/$(MV)/lib/*.help