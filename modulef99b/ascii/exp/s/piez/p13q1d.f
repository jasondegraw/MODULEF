      SUBROUTINE P13Q1D(NBPOLY,NPI,POL,DPOL,X,Y,Z)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  S.P. P13Q1D : CALCULER F1,F2,F3,DFM1,DP,DELTA ( HEXA PQ1D )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DOUBLE PRECISION POL,DPOL,DELTA,XX,YY,ZZ,DF(3,3),
     +                 F1,F2,F3,D,DFM1,DP
      DIMENSION POL(NBPOLY,*),DPOL(3,NBPOLY,*),X(*),Y(*),Z(*)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP,
     +              F1(9),F2(9),F3(9),DFM1(3,3,8),DP(3,8,8),
     +              DELTA(8),NXX(422)
C
C    F1,F2,F3,DFM1,DELTA
C    -------------------
C--- NPI=NB DE POINTS DE LA FORMULE D'INTEGRATION
      DO 2 L=1,NPI
C-- CALCUL DE LA JACOBIENNE DF
         CALL AZEROD(3,3,1,DF)
         XX = 0.D00
         YY = 0.D00
         ZZ = 0.D00
         DO 3 I=1,NBPOLY
            XX  = XX + POL(I,L) * X(I)
            YY  = YY + POL(I,L) * Y(I)
            ZZ  = ZZ + POL(I,L) * Z(I)
            DO  3  ILI =1,3
                DF(ILI,1) = DF(ILI,1) + DPOL(ILI,I,L) * X(I)
                DF(ILI,2) = DF(ILI,2) + DPOL(ILI,I,L) * Y(I)
                DF(ILI,3) = DF(ILI,3) + DPOL(ILI,I,L) * Z(I)
    3    CONTINUE
C--CALCUL DES FONCTIONS Fi AFFINES 
         F1(L) = XX
         F2(L) = YY
         F3(L) = ZZ
C--CALCUL DE DFM1:    DF*DFM1=D*I
C--AVEC D=DET(DF)
         CALL AINV3D(DF(1,1),DFM1(1,1,L),D)
         DELTA(L) = DABS(D)
C
C    DP = DET(DF)*DF-1 * DPOL 
C    -------------------------
         CALL AB0D(3,3,8,DFM1(1,1,L),DPOL(1,1,L),DP(1,1,L))
    2 CONTINUE
C
C    COORDONNEES DU BARYCENTRE DE L'ELEMENT COURANT
C    ----------------------------------------------
      XX  = 0.D00
      YY  = 0.D00
      ZZ  = 0.D00
      L   = NPI + 1
      DO 5 I=1,NPI
         XX = XX + X(I)
         YY = YY + Y(I)
         ZZ = ZZ + Z(I)
    5 CONTINUE
      F1(L) = XX/8.D0
      F2(L) = YY/8.D0
      F3(L) = ZZ/8.D0
      RETURN
      END
