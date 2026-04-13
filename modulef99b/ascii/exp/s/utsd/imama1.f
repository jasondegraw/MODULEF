      SUBROUTINE IMAMA1(NTY,I,J1,J2,N5,AMAT6,DMAT6)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : IMPRIMER LES COEFFICIENTS J1 A J2 DE LA LIGNE I DE LA MATRICE
C ---   AMAT6 SI NTY=2 MATRICE REELLE SIMPLE PRECISION
C       DMAT6        5                DOUBLE PRECISION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET  LABO ANALYSE NUMERIQUE PARIS DECEMBRE 79
C ......................................................................
      REAL AMAT6(*)
      DOUBLE PRECISION DMAT6(*)
      DIMENSION N5(*)
  100 FORMAT(1X,2('-'),' LIGNE : ',I6,' : ADRESSE DANS AMAT5 (6)',
     +       ' DU PREMIER COEFFICIENT : ',I10/
     +       4('  (',I4,',',I4,') = ',G13.6,2X))
  101 FORMAT(1X,2('-'),' ROW   : ',I6,' : ADDRES IN AMAT5 (6)',
     +       ' OF THE FIRST COEFFICIENT : ',I10/
     +       4('  (',I4,',',I4,') = ',G13.6,2X))
  200 FORMAT(/A)
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
      IF ( NTY .EQ. 2 ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,101) I,J1,(I,N5(J),AMAT6(J),J=J1,J2)
         ELSE
            WRITE (IMPRIM,100) I,J1,(I,N5(J),AMAT6(J),J=J1,J2)
         END IF
      ELSE IF ( NTY .EQ. 5 ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,101) I,J1,(I,N5(J),DMAT6(J),J=J1,J2)
         ELSE
            WRITE (IMPRIM,100) I,J1,(I,N5(J),DMAT6(J),J=J1,J2)
         END IF
      ELSE
         WRITE (IMPRIM,200) ' %% ERREUR IMAMA1 : TYPE ??? . STOP '
         STOP
      END IF
      END
