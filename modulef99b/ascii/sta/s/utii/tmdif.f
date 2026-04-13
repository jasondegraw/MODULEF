      SUBROUTINE TMDIF(M,NNO,IATAB,MDIFF)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ROUTINE CACULANT LE MAXIMUM PLUS UN DES VALEURS ABSOLUES DES
C ---   DIFFERENCES ENTRE LES VALEURS ENTIERES CONTENUES DANS LE TABLEAU
C       DE M POINTE PAR IATAB.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D'ENTREE :
C -------------------
C   M     : SUPER-TABLEAU.
C   NNO   : NOMBRE DE VALEURS DANS LE TABLEAU CONSIDERE.
C   IATAB : ADRESSE DANS M DU TABLEAU CONSIDERE.
C PARAMETRE DE SORTIE :
C -------------------
C   MDIFF = 1 + MAX DES VALEURS ABSOLUES DES DIFFERENCES ENTRE LES VALEU
C           ENTIERES DU TABLEAU CONSIDERE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : J. BOURGEOIS   UNIVERSITE DE NEUCHATEL   MARS 1987
C ......................................................................
C
      INTEGER M(*),NNO,IATAB,MDIFF
C
      MDIFF=0
      DO 20 I=0,NNO-2
        DO 10 J=I+1,NNO-1
          IF ( ABS(M(IATAB+I)-M(IATAB+J)) .GT. MDIFF ) THEN
            MDIFF=ABS(M(IATAB+I)-M(IATAB+J))
          END IF
   10   CONTINUE
   20 CONTINUE
C
      END
