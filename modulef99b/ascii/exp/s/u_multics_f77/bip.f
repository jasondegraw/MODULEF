      SUBROUTINE BIP(N)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SIGNAL SONOR
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C      N  : NOMBRE DE 'BIP'
C  REMARQUE :
C     SUBROUTINE NON PORTABLE
C     UTILISE ICI LE CODE ASCII
C     FAIT AUTANT DE LIGNES BLANCHES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  AUTEUR : A.GOLGOLAB INRIA 1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DO 1 I = 1 , N
         PRINT * , CHAR(7)
    1 CONTINUE
      END
