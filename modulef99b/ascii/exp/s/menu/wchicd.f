      SUBROUTINE WCHICD(ICODE,MENU,ITEM,CODE,ETAT,NUFEN)
C ======================================================================
C BUT : INFO A PARTIR D'UN CODE ENTIER
C ======================================================================
C ENTREE:
C     CODE : CODE
C SORTIE:
C     MENU : MENU CONTENANT L'ITEM DE CODE CODE
C     ITEM : ITEM CORRESPONDANT
C     ICODE: CODE ENTIER
C     ETAT : ETAT D'ACTIVITE (CORRECTE SI IL Y A MEMOIRE)
C     NUFEN: NUMERO DE LA FENETRE DU MENU
C     NUGLO : NUMERO GLOBAL DU MENU
C     NUITE : NUMERO DE L'ITEM
C ATTENTION:
C     RETOURNE LE PREMIER CODE RENCONTRE
C     SI PAS D'UNICITE --> ALEATOIRE
C =====================================================================
C     PROGRAMMEUR :     A.GOLGOLAB INRIA FEV 1989
C ======================================================================
      CHARACTER*20 CODE,MENU,ITEM
      LOGICAL ETAT
C
      CALL FNDICD(ICODE,MENU,ITEM,CODE,ETAT,NUFEN,NUGLO,NUITE)
      END
