      SUBROUTINE ECR002 (NOMT,TABLE,L)
C
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU D'UN TABLEAU REEL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C-----------------------------------------------------------------------
C
      CHARACTER*4  NOMT
      REAL         TABLE(L)
      IMPRIM=IINFO ('I')
      WRITE (IMPRIM,'(//10X,''IMPRESSION DU TABLEAU D''''IDENTIFICATEUR 
     .-'',A4/)')  NOMT
      WRITE (IMPRIM,'(6G12.4)')  TABLE
      WRITE (IMPRIM,'(10X,''NOMBRE DE VARIABLES IMPRIMEES : '',I5)')  L
      END
