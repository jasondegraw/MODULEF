      SUBROUTINE MMMAM1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,AE)
C **********************************************************************
C BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE POUR UN PROBLEME
C ---   MAXWELL EN FORMULATION MIXTE. ELEMENT : TRIAMAM1
C **********************************************************************
C PARAMETRES D ENTREE : VOIR TR2P1D
C -------------------
C
C PARAMETRE RESULTAT :
C ------------------
C AE : MATRICE ELEMENTAIRE DE MASSE DE L ELEMENT
C      SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS
C      DE LA GAUCHE VERS LA DROITE EST STOCKEE
C **********************************************************************
C PROGRAMMEUR : LE MEUR    L.A.L ORSAY   1990
C **********************************************************************
      INTEGER NOCAL,NOTEL(*),NMMAST,NTYTA,NINDI,NSTOC,NBREMO
      INTEGER IN1,INDICS,IN3,IN4,NWW,I,J,II,IJ,KI,KJ,N1,KBASE(3)
      DOUBLE PRECISION  AE(*)
      DOUBLE PRECISION  DXX(3),DYY(3),DD
      REAL X(*),Y(*),XX(3),YY(3),SENS,SURF,AA(6),FIJ
      REAL POI(4),PX(4),PY(4),PG(4,3),NIX,NIY,NJX,NJY,XG,YG
      COMMON/THELA0/IN1,INDICS,IN3,IN4,SENS(3),SURF,NWW(1016)
C
      DATA PG(1,1)/0.333333333/ PG(1,2)/0.333333333/
      DATA PG(1,3)/0.333333333/
      DATA PG(2,1)/0.2/  PG(2,2)/0.2/  PG(2,3)/0.6/
      DATA PG(3,1)/0.2/  PG(3,2)/0.6/  PG(3,3)/0.2/
      DATA PG(4,1)/0.6/  PG(4,2)/0.2/  PG(4,3)/0.2/
      DATA POI/-0.5625,0.5208333,0.5208333,0.5208333/
C
      NTYTA = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
      NSTOC  = 1
      NMMAST = 6*NBREMO
      IF(NOCAL-1) 1,1,2
    1 NINDI  = 1
      RETURN
    2 IF(INDICS) 3,3,4
    3 CALL SGNTRI(X,Y,XX,YY,SENS)
      XX(3) = -XX(3)
      YY(3) = -YY(3)
      DO 5 I=1,3
        DXX(I) = DBLE(XX(I))
        DYY(I) = DBLE(YY(I))
    5 CONTINUE
      DD = DXX(1)*DYY(3)-DYY(1)*DXX(3)
      DD = ABS(DD)
      SURF = SNGL(DD)/2.
      INDICS = 1
    4 CONTINUE
      DO 6 IJ=1,4
        PX(IJ) = PG(IJ,1)*X(1)+PG(IJ,2)*X(2)+PG(IJ,3)*X(3)
        PY(IJ) = PG(IJ,1)*Y(1)+PG(IJ,2)*Y(2)+PG(IJ,3)*Y(3)
    6 CONTINUE
      KBASE(1)=3
      KBASE(2)=1
      KBASE(3)=2
C
C     ---- CALCUL DE AE(I) ----
C
      DO 7 IJ=1,6
        AA(IJ) = 0.
    7 CONTINUE
      DO 8 IJ=1,4
        XG = PX(IJ)
        YG = PY(IJ)
        DO 9 II=1,3
          KI  = KBASE(II)
          NIX = Y(KI)-YG
          NIY = XG-X(KI)
          DO 10 J=II,3
            KJ  = KBASE(J)
            NJX = Y(KJ)-YG
            NJY = XG-X(KJ)
            N1  = (J-1)*J/2+II
            FIJ = (NIX*NJX+NIY*NJY)*YG/(4.*SURF)
            AA(N1) = AA(N1)+FIJ*POI(IJ)
   10     CONTINUE
    9   CONTINUE
    8 CONTINUE
      DO 11 II=1,3
        DO 12 J=II,3
          N1 = (J-1)*J/2+II
          AE(N1) = DBLE(AA(N1)*SENS(II)*SENS(J))
   12   CONTINUE
   11 CONTINUE
      RETURN
      END
