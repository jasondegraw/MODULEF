      SUBROUTINE TRVI3D (M,IPE,GEO4,GEO5,GEO6,COORNO,SOL,OPTION,IOPT1,
     +NAF2,RAP,ITRAIT,LSHRNK,TRANSP,TRTNOE,REMPLI,SOFTCO)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : TRACER DES VITESSES SUR UNE FACE SELECTIONNEE D'UN ELEMENT
C         D'UN MAILLAGE 3D.
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREE :
C  ------
C      IPE   : POINTEUR DANS GEO4 DE LA FACE CONSIDEREE
C      SOL   : SOLUTION EXTRAITE DE B4 CORRESPONDANT AU CAS DE CHARGE
C              ET AU DEGRE DE LIBERTE CONSIDERE
C      OPTION: OPTION DE MACHINE (EFFACEMENT SELECTIF OU PAS)
C      IOPT1 : IOPTRA(1)
C      NAF2  : TABLEAU DES ARETES NON COPLANAIRES
C      ITRAIT: TYPE DE TRAIT POUR LES ISOVALEURS
C      LSHRNK: .TRUE. SI ON FAIT UN SHRINK
C      SOFTCO: .TRUE. SI ON FAIT UN SOFTCOPIE
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA-JUILLET 1987
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION COORP(3,20),COORN(3,20)
     +,NONO(20),NUAR(20),NAF2(*),COORNO(3,*)
      INTEGER GEO4(*),GEO5(*),OPTION,COL1,COL2,COULRF,N(8)
      REAL GEO6(*),SOL(3,*),XX(20),YY(20),ZZ(20)
      LOGICAL LSHRNK,LOPT,TRANSP,SOFTCO,REMPLI,TRTNOE(*)
      EXTERNAL COULRF
      COMMON/ COMCHA /IELEM,LINDIC,IEQUI,NEQUI,NDSMT,NDT,NTAB4,IFLEC,
     +                VALMIN,VALMAX,SHRINK,RAPORT,FLECHE,VMIN,VMAX
C
      CALL INBCOL(NBCOL)
      CALL COORPF(ABS(IPE),GEO4,GEO5,GEO6,NONO,NNO,NUAR,NCGF)
      CALL COORPO (NNO,NONO,GEO6,COORP)
      IF ( LSHRNK ) CALL COPOSH ( NNO,COORP,3 ,SHRINK)
      DO 11 I=1,NNO
         DO 12 J=1,3
            COORN(J,I) = COORNO(J,NONO(I))
   12    CONTINUE
   11 CONTINUE
      IF ( LSHRNK ) CALL COPOSH ( NNO,COORN,3,SHRINK )
C ------ TRACE -----
C     ---- ON TRACE LE CONTOUR DU MAILLAGE
      IF ( TRANSP ) GOTO 150
      IREF = GEO4(IPE+NNO+2)
      COL1 = COULRF(IREF)
      IF ( IOPT1 .LT. 0 .OR. LSHRNK ) THEN
         COL2 = COULRF(-2)
      ELSE
         COL2 = COL1
      ENDIF
      IF ( NBCOL .LE. 2 ) THEN
         COL1 = 0
         COL2 = 1
      ENDIF
      IF ( NNO.EQ.3 .OR. NNO.EQ.4 ) THEN
         DO 1 I = 1 , NNO
            N(I) = I
    1    CONTINUE
      ELSE IF ( NNO .EQ. 6 ) THEN
         N(1) = 1
         N(2) = 4
         N(3) = 2
         N(4) = 5
         N(5) = 3
         N(6) = 6
      ELSE IF ( NNO .EQ. 8 ) THEN
         N(1) = 1
         N(2) = 5
         N(3) = 2
         N(4) = 6
         N(5) = 3
         N(6) = 7
         N(7) = 4
         N(8) = 8
      ENDIF
      DO 2  I = 1 , NNO
         XX(I) = COORP( 1 , N(I) )
         YY(I) = COORP( 2 , N(I) )
         ZZ(I) = COORP( 3 , N(I) )
    2 CONTINUE
      CALL POLY3F(XX,YY,ZZ,NNO,COL1,COL2,2)
  150 CONTINUE
      IF ( LSHRNK ) GOTO 200
C           -- ON TRACE LES ARETES NON COPLANAIRES
      DO 30 I=1,NNO
         IF ( NAF2(NUAR(I)) .NE. 0 ) THEN
            IAG5 = 3*NUAR(I) - 2
            NS1 = GEO5( IAG5 )
            NS2 = GEO5( IAG5+1 )
            X1 = GEO6( 3*NS1 - 2 )
            Y1 = GEO6( 3*NS1 - 1 )
            Z1 = GEO6( 3*NS1 )
            X2 = GEO6( 3*NS2 - 2 )
            Y2 = GEO6( 3*NS2 - 1 )
            Z2 = GEO6( 3*NS2 )
            IF (  REMPLI ) THEN
               CALL LIGH3(-1,-1,0)
            ELSE
               CALL LIGH3(-1,-1,COULRF(-2))
            ENDIF
            IF ( NBCOL .LE. 2 ) CALL LIGH3(-1,-1,1)
            CALL MOV3TO(X1,Y1,Z1)
            CALL LIN3TO(X2,Y2,Z2)
         ENDIF
   30 CONTINUE
  200 CONTINUE
C  --- TRACE DE LA FLECHE
      CALL LIGH3(-1,-1,COULRF(-2))
      DO 13 I=1 , NNO
         IF ( TRANSP ) THEN
            IF ( TRTNOE(NONO(I)) ) GOTO 13
         ENDIF
         IF( TRANSP ) TRTNOE(NONO(I)) = .TRUE.
         X = COORN( 1 , I )
         Y = COORN( 2 , I )
         Z = COORN( 3 , I )
         U = SOL( 1 , NONO(I) ) * RAP
         V = SOL( 2 , NONO(I) ) * RAP
         W = SOL( 3 , NONO(I) ) * RAP
         CALL FLECH3(X,Y,Z,U,V,W,IFLEC)
   13 CONTINUE
      END
