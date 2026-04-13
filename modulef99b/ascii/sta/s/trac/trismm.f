      SUBROUTINE TRISMM(VAL,NS,VALMIN,VALMAX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :    MIM ET MAX DE VAL
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  --------------
C  NS     : NOMBRE DE SOMMETS
C  VAL    : FONCTION
C  ...................................................................
      DIMENSION VAL(*)
C
      VALMAX = - RINFO('GRAND')
      VALMIN = - VALMAX
      DO 1 I = 1 , NS
           VALMAX =  MAX( VAL(I),VALMAX )
           VALMIN =  MIN( VAL(I),VALMIN )
    1 CONTINUE
      END
