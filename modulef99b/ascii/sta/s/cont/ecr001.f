      SUBROUTINE ECR001 (NOMT,TABLE,L)
C
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU D'UN TABLEAU ENTIER.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C-----------------------------------------------------------------------
C
      CHARACTER*4  NOMT
      INTEGER      TABLE(L)
      IMPRIM=IINFO ('I')
      WRITE (IMPRIM,'(//10X,''IMPRESSION DU TABLEAU D''''IDENTIFICATEUR 
     .-'',A4/)')  NOMT
      WRITE (IMPRIM,'(8I10)')  TABLE
      WRITE (IMPRIM,'(10X,''NOMBRE DE VARIABLES IMPRIMEES : '',I5)')  L
      END
