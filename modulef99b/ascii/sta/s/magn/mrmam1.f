      SUBROUTINE MRMAM1(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,AE)
C **********************************************************************
C BUT: CALCUL DE LA MATRICE ELEMENTAIRE DE RIGIDITE POUR UN PROBLEME
C ---  MAXWELL EN FORMULATION MIXTE.ELEMENT : TRIAMAM1
C
C **********************************************************************
C PARAMETRES D ENTREE : VOIR TR2P1D
C -------------------
C
C PARAMETRE RESULTAT :
C ------------------
C AE : MATRICE ELEMENTAIRE DE RIGIDITE DE L ELEMENT
C      SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS
C      DE LA GAUCHE VERS LA DROITE,EST STOCKEE
C **********************************************************************
C PROGRAMMEUR  TOUZE    L.A.L ORSAY   1990
C **********************************************************************
      INTEGER NOCAL,NOTEL(*),NMMAST,NTYTA,NINDI,NSTOC,NBREMO
      INTEGER IN1,INDICS,IN3,IN4,NWW,I,J,II,IJ,N1
      DOUBLE PRECISION AE(*)
      DOUBLE PRECISION DXX(3),DYY(3),DD
      REAL X(*),Y(*),XX(3),YY(3),SENS,SURF,AIJ,RG
      COMMON/THELA0/IN1,INDICS,IN3,IN4,SENS(3),SURF,NWW(1016)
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
C
C     ---- CALCUL DE AE(I) ----
C
      DO 7 IJ=1,6
        AE(IJ) = 0.
    7 CONTINUE
      RG = (Y(1)+Y(2)+Y(3))/3.
      AIJ = RG/(SURF)
      DO 11 II=1,3
        DO 12 J=II,3
          N1 = (J-1)*J/2+II
          AE(N1) = DBLE(AIJ*SENS(II)*SENS(J))
   12   CONTINUE
   11 CONTINUE
      RETURN
      END
