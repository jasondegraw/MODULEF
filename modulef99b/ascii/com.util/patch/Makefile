#                 REMISE A JOUR DE SOURCES DE MODULEF
#                 -----------------------------------


# Initialisation de quelques variables
# ------------------------------------

#   - Liste des variables NON  MODIFIABLES

racine=$(MR)/ascii/com.util/patch
SHELL=/bin/sh
CC=cc
MAJ=$(MR)/ascii/sta/etc/maj.fo
Configure=config.sh


# Initialisation de la variable patch

PATCH= $(racine)/patch-2.0.12u7/patch
chemin_patch= $(racine)/patch-2.0.12u7
Install=

# Cibles permettant la remise a jour des sources de Modulef
# ---------------------------------------------------------


modifier :  prepatch  $(MAJ)
	 cd $(MR)/ascii/sta/s ;\
	 $(racine)/prepatch  $(MAJ) $(racine) $(PATCH)

prepatch : prepatch.c
	$(CC) -o $@ $?

$(MAJ):

# Cibles permettant de recreer la commande patch
# ----------------------------------------------

patch : $(chemin_patch)/Configure
	cd $(chemin_patch) ; make $(Install)

$(chemin_patch)/Configure : $(chemin_patch)/$(Configure) 

$(chemin_patch)/$(Configure) :
	cd $(chemin_patch) ; Configure

init_apollo:
	cd $(chemin_patch) ;\
        cp $(Configure).apollo $(Configure) ;\
        cp config.h.apollo config.h ;\
        cp Makefile.apollo Makefile

init_sun4:
	cd $(chemin_patch) ;\
        cp $(Configure).sun4 $(Configure) ;\
        cp config.h.sun4 config.h ;\
        cp Makefile.sun4 Makefile

clean :
	cd $(chemin_patch) ; rm -f config.sh config.h Makefile *.o  patch

cleanpre :
	rm -f prepatch patch.log patch.tmp

