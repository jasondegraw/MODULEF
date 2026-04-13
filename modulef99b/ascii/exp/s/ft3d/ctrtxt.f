      SUBROUTINE CTRTXT(DELTAX,DELTAY)
      REAL DELTAX,DELTAY
C----------------------------------------------------------------------
C     BUT : POSITIONNER  A DELTAX,DELTAY  (DANS LE REPERE LIE AU TEXTE)
C          L'ORIGNE DES TRACER DE TEXT DE
C         0,0   => CAS STANDART
C         .5 .5 => TEXT CENTRE EN X ET Y
C----------------------------------------------------------------------
      INTEGER IBIDON(1)
      REAL V(2)
      V(1)=DELTAX
      V(2)=DELTAY
      CALL  PERFGN(32,V,V,V,0,0,0,IBIDON,' ')
      END
