      SUBROUTINE ECR004 (NOMT,TABLE,L)
C
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU D'UN TABLEAU DE CARACTERES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C-----------------------------------------------------------------------
C
      CHARACTER*4   NOMT,TEXTE*72
      INTEGER       TABLE(L,*),ITEXTE(18)
      EQUIVALENCE   (ITEXTE(1),TEXTE)
C
      IMPRIM = IINFO ('I')
      WRITE (IMPRIM,'(//10X,''IMPRESSION DU TABLEAU D''''IDENTIFICATEUR 
     .-'',A4/)')  NOMT
      DO 2 I=1,L
      DO 1 J=1,18
    1 ITEXTE(J) = TABLE(I,J)
      WRITE (IMPRIM,'(1X,A)')  TEXTE
    2 CONTINUE
      WRITE (IMPRIM,'(10X,''NOMBRE DE VARIABLES IMPRIMEES : '',I5)')  L
      END
