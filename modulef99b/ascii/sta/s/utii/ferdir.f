      SUBROUTINE FERDIR(IUNIT,M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ACCES DIRECT - FERMETURE D'UN FICHIER
C
C PARAMETRES D'ENTREE :
C     IUNIT : NUMERO D'UNITE DU FICHIER (SEULE SA VALEUR ABS. IMPORTE)
C     M     : SUPER-TABLEAU (INUTILISE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - AVRIL 85
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER M(*)
      COMMON /COMDIR/ MLON(0:99),MPGE(0:99),MPGD(0:99)
 1000 FORMAT (/' FERMETURE DU FICHIER',I6/
     +   '    PLUS GRAND NUMERO DE PAGE EFFECTIF :',I6/
     +   '    PLUS GRAND NUMERO DE PAGE DEMANDE  :',I6)
C
      IUNITA = ABS(IUNIT)
      IF (IUNITA.GT.99) CALL MESDIR(IUNITA,99,0,1)
      IF (IINFO('BAVARD').GT.0)
     +   WRITE (IINFO('I'),1000) IUNITA,MPGE(IUNITA),MPGD(IUNITA)
      CLOSE(IUNITA)
      MLON(IUNITA) = 0
      END
