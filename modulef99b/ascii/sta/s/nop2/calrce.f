      SUBROUTINE CALRCE(COOR,ISOM,VOLUME,CENTRE,RAYON)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCULER LES CENTRES ET LE CARRE DU RAYON DES BOULES
C  ---   CIRCONSCRITES A L ELEMENT ISOM(1,2,3)
C
C  IN  : COOR,ISOM(3),VOLUME
C  OUT : CENTRE(2),RAYON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HERMELINE  L. LOTH  PL. GEORGE    FEVRIER 1984-91
C  ...................................................................
      REAL    COOR(2,*),CENTRE(2)
      INTEGER IN1,IND2,IND3,ISOM(3)
C
      DELTA = VOLUME
      IND1 = ISOM(1)
      IND2 = ISOM(2)
      IND3 = ISOM(3)
      XM12 = COOR(1,IND1) - COOR(1,IND2)
      YM12 = COOR(2,IND1) - COOR(2,IND2)
      XM13 = COOR(1,IND1) - COOR(1,IND3)
      YM13 = COOR(2,IND1) - COOR(2,IND3)
      XP12 =  COOR(1,IND1) + COOR(1,IND2)
      YP12 =  COOR(2,IND1) + COOR(2,IND2)
      XP13 =  COOR(1,IND1) + COOR(1,IND3)
      YP13 =  COOR(2,IND1) + COOR(2,IND3)
      B1   = 0.5 * ( XM12 * XP12 + YM12 * YP12 )
      B2   = 0.5 * ( XM13 * XP13 + YM13 * YP13 )
      CENTRE(1) =   ( B1 * YM13 - B2 * YM12 ) / DELTA
      CENTRE(2) =   ( XM12 * B2 - XM13 * B1 ) / DELTA
      DD    = ( COOR(1,IND1) - CENTRE(1) ) ** 2
     +      + ( COOR(2,IND1) - CENTRE(2) ) ** 2
C     LE CARRE DU RAYON
      RAYON = DD
      END
