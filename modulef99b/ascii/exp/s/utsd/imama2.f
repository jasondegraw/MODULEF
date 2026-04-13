      SUBROUTINE IMAMA2(NTY,NTDL,AMAT6,DMAT6)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : IMPRIMER LES NTDL-ERES VARIABLES DU TABLEAU AMAT6 SI NTY=2
C ---                                               DMAT6       >4
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : X.DESROCHES  LABO ANALYSE NUMERIQUE PARIS 15/10/79
C ......................................................................
      REAL AMAT6(*)
      DOUBLE PRECISION DMAT6(*)
  100 FORMAT(1X,6('-'),' COEFFICIENTS DE LA MATRICE DIAGONALE : '/
     +       4(' (',I5,') = ',G13.6,3X))
  101 FORMAT(1X,6('-'),' COEFFICIENTS OF THE DIAGONAL MATRIX : '/
     +       4(' (',I5,') = ',G13.6,3X))
  200 FORMAT(/A)
C
      IMPRIM = IINFO('I')
      ILANG  = IINFO('LANGUE')
C
      IF ( NTY .EQ. 2 ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,101) (I,AMAT6(I),I=1,NTDL)
         ELSE
            WRITE (IMPRIM,100) (I,AMAT6(I),I=1,NTDL)
         END IF
      ELSE IF ( NTY .EQ. 5 ) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,101) (I,DMAT6(I),I=1,NTDL)
         ELSE
            WRITE (IMPRIM,100) (I,DMAT6(I),I=1,NTDL)
         END IF
      ELSE
         WRITE (IMPRIM,200) ' %% ERREUR IMAMA2 : TYPE ??? . STOP '
         STOP
      END IF
      END
