      SUBROUTINE MSQCLA(OBS,PVU,IVERT,ALPHA,BETA,X1,Y1,NEWCHA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DEFINIR UNE ACTION 3D (  ZOOM + PARTICULIEREMENT OU AUTRE )
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : PL. GEORGE E. SALTEL INRIA 1986
C  ...................................................................
      CHARACTER*1 NEWCHA
      REAL MASQUE(4),MAT(4,4),MAT1(4,4),P2(4),PP2(4),PVU(3),OBS(3)
      COMMON/ COMTRU /ITERM,IPAR(10),IELEG,LUXE,NDES
      COMMON/ COMTRF /XMIF(6),XMAF(6),YMIF(6),YMAF(6)
C
      IFEN = 5
      IF ( IELEG .EQ. 1 ) IFEN = 1
      IF ( ABS(ALPHA) .LE. .001 ) ALPHA = .2
      CALL FENTRI(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
      CALL FENTR2(XMIF(IFEN),XMAF(IFEN),YMIF(IFEN),YMAF(IFEN))
      DXF = XMAF(IFEN) - XMIF(IFEN)
      DYF = YMAF(IFEN) - YMIF(IFEN)
      IF ( DXF .LE. DYF ) THEN
         BET = ATAN( ( DYF / DXF ) * TAN( ALPHA ) )
      ELSE
         BET = ALPHA
         ALPHA = ATAN( ( DXF / DYF ) * TAN( BET ) )
      END IF
         MASQUE(1) = - TAN( ALPHA )
         MASQUE(2) =   TAN( ALPHA )
         MASQUE(3) = - TAN( BET  )
         MASQUE(4) =   TAN( BET  )
      CALL MASQUI(MASQUE(1),MASQUE(2),MASQUE(3),MASQUE(4))
      CALL MASQU2(MASQUE(1),MASQUE(2),MASQUE(3),MASQUE(4))
      CALL GETXYC(X1,Y1,NEWCHA)
      IF ( NEWCHA .NE. '5' ) THEN
C        ---   CAS AUTRE QU'UN ZOOM + :
         RETURN
      END IF
C        ---   CAS D'UN ZOOM + :
      CALL GETXYC(X2,Y2,NEWCHA)
      XMI = MIN( X1,X2 )
      XMA = MAX( X1,X2 )
      YMI = MIN( Y1,Y2 )
      YMA = MAX( Y1,Y2 )
      XP = ( XMI + XMA ) / 2.
      YP = ( YMI + YMA ) / 2.
C     ---   DISTANCE DE PVU A OBS :
      D = SQRT( (PVU(1) - OBS(1))**2 + (PVU(2) - OBS(2))**2
     +        + (PVU(3) - OBS(3))**2 )
C     ---  CALCUL DES MATRICES DE CHANGEMENT DE REPERE :
      CALL MATUNI(MAT)
      CALL REPERR(OBS(1),OBS(2),OBS(3),PVU(1),PVU(2),PVU(3),IVERT,MAT)
      THETA = 0.
      CALL ROTT(3,THETA,MAT)
      CALL INVMAT(MAT,MAT1)
      P2(4)  = 1.
      PP2(4) = 1.
C     ---   PVU DANS LE REPERE OBSERVATEUR :
      IF ( ALPHA .EQ. 0. ) THEN
         P2(1) = XP
         P2(2) = YP
         P2(3) = - D
      ELSE
         P2(1) = ( D*XP ) / ( XP*XP + YP*YP + 1. )
         P2(2) = ( D*YP ) / ( XP*XP + YP*YP + 1. )
         P2(3) =  - D     / ( XP*XP + YP*YP + 1. )
      END IF
C     ---   PVU DANS LE REPERE INITIAL :
      DO 1 I=1,3
         PP2(I) = P2(I)
    1 CONTINUE
      CALL TRSFO1(PP2,MAT1)
C     ---   NOUVEAU POINT REGARDE :
      DO 2 I=1,3
         PVU(I) = PP2(I)
    2 CONTINUE
C     ---   NOUVEAUX ANGLES DE REGARD :
      IF ( ALPHA .NE. 0. ) THEN
         ALPHA = 0.5 * ATAN ( XMA - XMI )
      END IF
C     ON MET DANS BETA LA DISTANCE
         BETA  = D
      END
