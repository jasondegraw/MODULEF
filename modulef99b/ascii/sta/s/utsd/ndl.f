      FUNCTION NDL(I)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C CETTE FUNCTION DOIT ETRE APPELEE APRES LRNDL1
C                                  -----
C NDL(I+1)=NO GLOBAL DU DERNIER DEGRE DE LIBERTE ASSOCIE AU NOEUD I
C
C PARAMETRE D ENTREE :
C --------------------
C I     : NO DONT ON VEUT NDL(I)
C
C 3 VERSIONS POSSIBLES  1 : FORMULE A PARTIR DE ND (ETIQUETTE 21)
C --------------------  2 : RECHERCHE DANS LE TABLEAU NDL1 RESIDANT EN
C                           MEMOIRE CENTRALE (ETIQUETTE 22)
C                       3 : RECHERCHE SUR FICHIER
C LA VERSION 3 RECHERCHE L ENREGISTREMENT CONTENANT NDL(I) , LE LIT ET
C RENVOIE A L ETIQUETTE 24
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET INRIA PARIS OCTOBRE 1976 - JUIN 19
C ......................................................................
      COMMON M(1)
      NDL = NDL0(I,M)
      END
