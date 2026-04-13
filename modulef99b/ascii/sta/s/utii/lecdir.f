      SUBROUTINE LECDIR(IUNIT,IPAGE,MTAB)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ACCES DIRECT - LECTURE D'UNE PAGE
C
C PARAMETRES D'ENTREE :
C     IUNIT : NUMERO D'UNITE DU FICHIER (SEULE SA VALEUR ABS. IMPORTE)
C     IPAGE : NUMERO DE LA PAGE
C     MTAB  : TABLEAU A LIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER MTAB(*)
      COMMON /COMDIR/ MLON(0:99),MPGE(0:99),MPGD(0:99)
C
      IUNITA = ABS(IUNIT)
      IF (IUNITA.GT.99) CALL MESDIR(IUNITA,99,0,1)
      READ (UNIT=IUNITA,REC=IPAGE) (MTAB(I),I=1,MLON(IUNITA))
      END
