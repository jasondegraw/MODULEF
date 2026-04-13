      SUBROUTINE ECHENB(COOR,NP,B4)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     BUT : NORMALISE LES COORDONNEES ET LE CHAMP 
C     ---   (CF. ECHELI)
C     ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEURS : PL G  E S  INRIA 1993
C     ..................................................................
      REAL COOR(2,*),B4(*)
      REAL COEFI(2,2)
      COMMON /BOITEV/XMIN,XMAX,YMIN,YMAX,COEFI
  100 FORMAT(' ** ECHENB : NORMALISATION DES COORDONNES ET DU CHAMP')   #F
C 100 FORMAT(' ** ECHENB : SCALING OF COORDINATES AND STEPSIZES')       #GB
C
      DO 1 I=1,NP
         B4(I)        =  COEFI(1,1)*B4(I) 
         DO 1 J=1,2
            COOR(J,I) =  COEFI(1,J)*COOR(J,I) + COEFI(2,J)
    1 CONTINUE
      END
