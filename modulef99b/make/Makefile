# Initialisation de la variable MR
SHELL=/bin/sh
MV=sta
MR=/bidon
#-------------
dir=$(MR)/make
#
ms=$(MR)/ascii/$(MV)/s
mi=$(dir)/Install$(MM)

Install: verification  Creat 

$(MR)/make/com_maj_min:
	@rm -f $(MR)/make/com_maj_min
	@$(MR)/make/test_maj_min.sh $(MR)/make >$(MR)/make/com_maj_min

clean: verification 
	rm -f $(ms)/*/Makefile

veryclean: verification clean verifMM
	rm -rf $(mi) $(MR)/$(MM) 

verification:
	@if [  -z '$(MR)' ] ;\
	 then echo La variable MR n\'est pas initialisee dans le fichier Makefile;\
	      echo Elle doit avoir pour valeur `cd .. ; pwd` ; exit 1 ;\
	 else exit 0 ;fi
	@if [  -d '$(MR)/.' ] ; then :;\
	 else echo  $(MR) n\'est pas un directory ;\
	      echo La variable MR est probablement mal initialisee dans le fichier Makefile;\
	      echo Elle doit avoir pour valeur `cd .. ; pwd` ; exit 1 ; exit 1 ;fi
	@if [  -d '$(ms)/.' ] ; then :;\
	 else echo  $(ms) n\'est pas un directory ; exit 1 ;fi

verifMM:
	@if [  -z '$(MM)' ] ;\
	 then echo La variable MV n\'est pas initialisee lors de l\'appel du Makefile;\
	 else exit 0 ;fi

Creat:$(MR)/make/com_maj_min
	@$(MR)/make/CreatmakeMM.sh $(MR) $(MV) 

