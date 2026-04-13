      SUBROUTINE ECR003 (NOMT,TABLE,L)
C
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU D'UN TABLEAU LOGIQUE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C-----------------------------------------------------------------------
C
      CHARACTER*4  NOMT
      LOGICAL      TABLE(L)
      IMPRIM=IINFO ('I')
      WRITE (IMPRIM,'(//10X,''IMPRESSION DU TABLEAU D''''IDENTIFICATEUR 
     .-'',A4/)')  NOMT
      WRITE (IMPRIM,'(16L5)')  TABLE
      WRITE (IMPRIM,'(10X,''NOMBRE DE VARIABLES IMPRIMEES : '',I5)')  L
      END
