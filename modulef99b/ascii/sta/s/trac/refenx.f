      SUBROUTINE REFENX
C ======================================================================
C INITIALISER POUR L'IMAGE SUIVANTE
C ======================================================================
C A.GOLGOLAB INRIA MAI 1988
C ======================================================================
C
      REAL OBSS(3),PVUU(3)
      INTEGER PILE
      COMMON/ COMTRM /XXX(200),PILE(10),IDEP
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XMIO(10),XMAO(10),
     &                      YMIO(10),YMAO(10),ZMIO(10),ZMAO(10)
      COMMON/ COMTRG /IOPTVU(10,5),OBS(10,5,3),PVU(10,5,3),
     &                ALPHA(10,5),BETA(10,5),ANGVI(10,5),ANGEL(10,5),
     &                IVERTI(10,5),DMIN(10,5),DMAX(10,5)
C
C
      IMA = PILE(NUMBER)
      OBSS(1) = OBS(NUMBER,IMA,1)
      OBSS(2) = OBS(NUMBER,IMA,2)
      OBSS(3) = OBS(NUMBER,IMA,3)
      PVUU(1) = PVU(NUMBER,IMA,1)
      PVUU(2) = PVU(NUMBER,IMA,2)
      PVUU(3) = PVU(NUMBER,IMA,3)
      PI = 3.1415926
      DX = OBSS(1) - PVUU(1)
      DY = OBSS(2) - PVUU(2)
      DZ = OBSS(3) - PVUU(3)
      VISEE = ATANG( DY , DX )
      XLONG = ( DX*DX + DY*DY )
C      DIST  = SQRT( XLONG + DZ*DZ )      OPTIM
      XLONG = SQRT( XLONG )
      ELEVA = ATANG( DZ , XLONG )
      IF(ELEVA.GT.PI)THEN
        ELEVA=ELEVA-2.*PI
      ENDIF
C       ELEVATION ENTRE +PI  -PI
      IF ( ELEVA .GT. PI/2. ) THEN
         ELEVA = PI - ELEVA
         VISEE = VISEE + PI
      END IF
      IF ( ELEVA .LT. -PI/2. ) THEN
         ELEVA = - PI - ELEVA
         VISEE = VISEE + PI
      END IF
      IF ( VISEE .GT. 2.*PI ) THEN
         VISEE = VISEE - 2. * PI
      END IF
      IF ( VISEE .LT. - 2.*PI ) THEN
         VISEE = - VISEE - 2. * PI
      END IF
      ANGVI(NUMBER,IMA) = VISEE
      ANGEL(NUMBER,IMA) = ELEVA
C
      END
