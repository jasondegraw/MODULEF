      SUBROUTINE LEPDIR(IUNIT,IPAGE,MTAB,LTAB)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ACCES DIRECT - LECTURE PARTIELLE
C     LECTURE D'UN TABLEAU DE LONGUEUR INFERIEURE A CELLE D'UNE PAGE
C
C PARAMETRES D'ENTREE :
C     IUNIT : NUMERO D'UNITE DU FICHIER (SEULE SA VALEUR ABS. IMPORTE)
C     IPAGE : NUMERO DE LA PAGE
C     MTAB  : TABLEAU A LIRE
C     LTAB  : LONGUEUR EN MOTS DU TABLEAU A LIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER MTAB(*)
      IUNITA = ABS(IUNIT)
      IF (IUNITA.GT.99) CALL MESDIR(IUNITA,99,0,1)
      READ (UNIT=IUNITA,REC=IPAGE) (MTAB(I),I=1,LTAB)
      END
