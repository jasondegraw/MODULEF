      SUBROUTINE FONDES(M,IFON,ICODE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C           S.P. FONDES          (FONCTIONS INTERPRETEES)
C           -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ANALYSER LA DEFINITION D UNE FONCTION SANS RETOURNER SON IDENT.
C
C PARAMETRES D ENTREE :
C     M       : SUPER-TABLEAU
C
C PARAMETRES DE SORTIE :
C     IFON    : INDICE DE LA FONC. (NECESSAIRE POUR L EXECUTER ENSUITE)
C     ICODE   : CODE DE RETOUR (VOIR LE S.P. FONERR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PATRICK LAUG ; INRIA (3) 954 90 20 POSTE 508
C ......................................................................
      INTEGER M(*)
      CHARACTER*1 CFON
      CALL FONDEF(M,CFON,IFON,ICODE)
      END
