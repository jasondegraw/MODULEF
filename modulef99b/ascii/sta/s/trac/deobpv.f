      SUBROUTINE DEOBPV(B,VISEE,ELEVA,ALPHA,BETA,IVERT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PASSAGE ANGLES ( VISEE , ELEVATION , OUVERTURE EN DEGRES )
C  ---   A P-OBSERVATEUR ET P-VU
C        PUIS DEFINITION DE LA VISUALISATION ( VIA DEFVIS )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL. GEORGE  F. HECHT  INRIA 1986
C  ...................................................................
      REAL OBS(3),PVU(3)
      DIMENSION B(2,*),D(3)
C
      IF ( ABS(ALPHA) .LE. .001 ) ALPHA = .2
      DO 10 I=1,3
         D(I)  = B(2,I) - B(1,I)
         PVU(I) = ( B(1,I) + B(2,I) ) * .5
   10 CONTINUE
      R   = SQRT( D(1)*D(1) + D(2)*D(2) + D(3)*D(3) ) * .5
      AD  =  R / SIN( ALPHA )
      ADD = AD * COS( ELEVA )
      OBS(1) = ADD * COS( VISEE ) + PVU(1)
      OBS(2) = ADD * SIN( VISEE ) + PVU(2)
      OBS(3) = AD  * SIN( ELEVA ) + PVU(3)
C
      CALL DEFVIS(OBS,PVU,IVERT,ALPHA,BETA)
      END
