      SUBROUTINE TRSTFL(IOPTRA,STRESS,DIRMAX,NBCROI)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : TRACE  DES FLUX  EN BIDIMENSIONNEL
C   ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  B. MULLER   INRIA  1987
C  .....................................................................
      CHARACTER*4 CHAR4,CHAR72*72
      INTEGER IOPTRA(8),PILE,COL1,COL2,COULRF
      DIMENSION STRESS(*)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
      COMMON/ COMTRM /XMIM(10,5),XMAM(10,5),YMIM(10,5),YMAM(10,5),
     +                PILE(10),IDEP
      COMMON/ COMTRO /NUMBER,NBRESD,MODSD(10),XYZ(60)
      COMMON/ COMCHA /IETC(7),IFLEC,VALMIN,VALMAX,SHRINK,RAPORT,CMFLEC,
     +                VMIN,VMAX
  100 FORMAT(' ** WARNING TRSTFL : LA VALEUR ABSOLUE DU FLUX EST NUL' )
  101 FORMAT(' ** WARNING TRSTFL : THE ABSOLUTE VALUE OF THE FLOW IS'
     +      ,' ZERO')
C
      IF (NBCROI .EQ. 0) RETURN
      IF (DIRMAX .EQ. 0) THEN
        IMPRIM = IINFO('I')
        ILANG = IINFO('LANGUE')
        IF (ILANG .EQ. 0) THEN
          WRITE(IMPRIM,100)
        ELSE
          WRITE(IMPRIM,101)
        ENDIF
        RETURN
      ENDIF
      NUMMA = PILE(NUMBER)
      X1 = XMIM(NUMBER,NUMMA)
      X2 = XMAM(NUMBER,NUMMA)
      Y1 = YMIM(NUMBER,NUMMA)
      Y2 = YMAM(NUMBER,NUMMA)
      CALL MASQU2(X1,X2,Y1,Y2)
C
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
C DIFF = MIN( YMAF(IFEN) - YMIF(IFEN) , XMAF(IFEN) - XMIF(IFEN) ) OPTIM
      ECHELC = ( X2 - X1 ) * CMFLEC /
     +             ( (XMAF(IFEN) - XMIF(IFEN) ) * DIRMAX )
      EPS = .001
      DISTF  = ( X2 - X1 ) * EPS      /
     +             ( (XMAF(IFEN) - XMIF(IFEN) ) )
C
C     ------   LE TRACE   ------
C
      IAC2 = 2*NBCROI
      IAC3 = 4*NBCROI
      ITRAIT = IOPTRA(6)
      CALL DRAW3(ITRAIT)
      CALL INBCOL(NBCOL)
      IF (NBCOL.LE. 8) THEN
C              PAS LA COULEUR DU FOND POUR LES FACES
          COL1 = COULRF(-1)
C              COULEUR DU FOND POUR LES ARETES
          COL2 = 0
        ELSE
C              COULEUR FACE
          COL1 = COULRF(10)
C              COULEUR D'ARETE  ...............????
          COL2 = COULRF(15)
       END IF
      DO 21 J=1,NBCROI
         DIST = STRESS(IAC3 + J)*ECHELC
         XELM = STRESS(2*J -1)
         YELM = STRESS(2*J )
         XNOR = STRESS(IAC2 + 2*J -1)
         YNOR = STRESS(IAC2 + 2*J)
         IF (ABS(DIST) .GE. 1E-12) THEN
C       TRACER
            CALL DRAW3(ITRAIT)
            CALL LIGH3(-1,-1,COL1)
            CALL TRAFLE(XELM,YELM,DIST,XNOR,YNOR,COL1,COL2,IFLEC,DISTF)
         ENDIF
   21 CONTINUE
      END
