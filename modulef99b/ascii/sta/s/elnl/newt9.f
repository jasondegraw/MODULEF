      SUBROUTINE NEWT9(NDIM,NMAX,EPS2,RR,DLAM,FCOMPO,ITER,AN,AN1,GL,
     &                        IEAXI,GD)
C
C      RESOLUTION DU PROBLEME PAR UNE METHODE DE NEWTON
C     SUR R8 DANS LE CAS INCOMPRESSIBLE (ESPACE A:F=AF)
C     ET AVEC DAMPING
C
C ****************************************************************
C          AN1 INDIQUE LA VALEUR MINIMALE POUR RR
C          AN  INDIQUE L ERREUR COMMISE
C ****************************************************************
      DOUBLE PRECISION EPS2,RR,DLAM,AN,AN1,GL,F1,DX,D2X,B,
     &               F0,ALPHA,XL,D,DET,AF,S1,DET3,X,GD,GL0,
     &                C13,C23,C16,C43,C19,DIRL
      DIMENSION GL(9),DLAM(9),DX(8),D2X(8,8),XL(8,8),D(8),B(8),
     &           S1(8),KAD(9),GL0(8),DIRL(3)
      EXTERNAL FCOMPO
      COMMON/CONS1/C13,C23,C16,C43,C19,DIRL
      COMMON/CONS2/KAD
C
C                 INITIALISATION DES CONSTANTES D'ELASTICITE
      NDIM2=NDIM*NDIM
C
C             DETERMINATION DE L HYPERPLAN DE TRAVAIL A:F=AF
C
      AF=0.
      DO 4 I=1,NDIM2
 4       AF=AF+GL(I)*DLAM(I)
C
C         DETERMINATION DE K
C
      K=1
      DO 1 I=2,NDIM2
        IF (DABS(DLAM(I)).GT.DABS(DLAM(K))) K=I
 1    CONTINUE
C
      IF (IEAXI.NE.1) THEN
         NDIM1=8
         DO 7 I=1,9
            KAD(I)=I
            IF (I.GT.K) KAD(I-1)=I
 7       CONTINUE
      ELSE
        NDIM1=4
        KAD(1)=1
        KAD(2)=2
        KAD(3)=4
        KAD(4)=5
         KAD(5)=9
        KAD(6)=0
         DO 8 I=1,5
 8         IF (KAD(I).GE.K) KAD(I)=KAD(I+1)
      ENDIF
      DO 9 I=1,NDIM1
 9       GL0(I)=GL(KAD(I))
               CALL DOGDA9(RR,DLAM,GL,F1,DX,D2X,K,AF,-1,IEAXI)
C
C                     *********************
C                     * BOUCLE DE NEWTON  *
C                     *********************
C
       DO 15 ITER1 = 1,NMAX
C                         CALCUL DU GRADIENT
        CALL DOGDA9(RR,DLAM,GL,AN1,DX,D2X,K,AF,1,IEAXI)
            F0 = F1
C
C      TRAITEMENT DU REDEMARRAGE EVENTUEL
C
       DO 147 I=1,NDIM1
          D2X(I,I)=D2X(I,I)+GD
 147      DX(I)=DX(I)+GD*(GL(KAD(I))-GL0(I))
C                         INVERSION HESSIEN
      CALL CROUT9(D2X,XL,D,NDIM1)
C
      AN1=D(1)
      DO 149 I=2,NDIM1
      AN1=MIN(AN1,D(I))
 149  CONTINUE
      IF (AN1.LT.0.) THEN
          ITER=-ITER1
          RETURN
      ENDIF
      AN1=RR-AN1
      CALL DESREM(NDIM1,1,XL,D,DX,S1)
C
C
C                         ACTUALISATION
      AN = 0.D0
      DO 152 I = 1,NDIM1
         AN = AN+S1(I)**2
  152 CONTINUE
      X=0.
      DO 2 I=1,NDIM1
         GL(KAD(I)) = GL(KAD(I))-S1(I)
         X          = X+DLAM(KAD(I))*S1(I)
 2    CONTINUE
      GL(K) = GL(K)+X/DLAM(K)
C
C
C            TESTS ET DAMPING EVENTUEL
C
C
      CALL DOGDA9(RR,DLAM,GL,F1,DX,D2X,K,AF,0,IEAXI)
      IF (AN.LT.EPS2) GOTO 6
      DO 153 I=1,NDIM1
 153     F1 = F1+GD*.5*(GL(KAD(I))-GL0(I))**2
      IF (F1.GE.F0) THEN
C                        DAMPING
      ALPHA = 1.
      DO 158 L = 1,20
         ALPHA = ALPHA*.5
         X = 0.
         DO 1580 I=1,NDIM1
            GL(KAD(I)) = GL(KAD(I))+S1(I)*ALPHA
            X          = X-ALPHA*DLAM(KAD(I))*S1(I)
 1580    CONTINUE
         GL(K)=GL(K)+X/DLAM(K)
         CALL DOGDA9(RR,DLAM,GL,F1,DX,D2X,K,AF,0,IEAXI)
         DO 1581 I=1,NDIM1
 1581        F1=F1+GD*.5*(GL(KAD(I))-GL0(I))**2
         IF (F1.LT.F0) GOTO 15
 158  CONTINUE
      WRITE(IINFO('I'),1000)
1000  FORMAT(' ERREUR NEWT9 : DESCENTE IMPOSSIBLE')
      CALL TILT
      STOP
      ENDIF
 15   CONTINUE
      ITER=ITER1
C
C            SOLUTION DU PROBLEME SUR DET(GL)=1
C
 6    DET = DET3(IEAXI,NDIM,GL)
      DET = DET*(DABS(DET))**C43
      DO 5 I=1,NDIM2
 5       GL(I)=GL(I)*DET
      END
