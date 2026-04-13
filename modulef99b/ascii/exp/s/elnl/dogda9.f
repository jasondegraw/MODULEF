        SUBROUTINE DOGDA9(E1COR,AC,F,AN,DX8,D2X8,KK,AF,
     &                               MODE,IEAXI)
C ******************************************************************
C          SUBROUTINE DOGDA9 (CAS NDIM = 3)
C ******************************************************************
C  CETTE SUBROUTINE EST UTILISEE DANS DIRICA
C  POUR LA RESOLUTION D UN PROBLEME D ELASTICITE NON LINEAIRE
C  INCOMPRESSIBLE . L ENERGIE EST DE TYPE MOONEY-RIVLIN
C  W(I1,I2,I3) = 0.5*E1COR(I1-3)+0.5*E2*(I2-3)
C             + 0.5*G(ALLONGEMENT DANS LA DIRECTION DIR)
C      CE DERNIER TERME PERMET DE TENIR COMPTE DE L ANISOTROPIE
C      DU MATERIAU (DIRECTION PRIVILEGIEE).
C
C     OU I1 ET I2 SONT LES INVARIANTS REDUITS DE TFF
C ...................................................................
C     PARAMETRES :
C     ----------
C       ENTREES: F(9) POINT OU LA FONCTION EST CALCULEE
C                AC(3,3) TERMES DU PREMIER ORDRE
C                E1COR  =  1ER COEFF DE L'ENERGIE
C                MODE  =  -1 SI CALCUL DE W ET INITIALISATION DES
C                          CONSTANTES
C                      =  0 SI CALCUL DE W
C                      =  1 SI CALCUL DE SES DERIVEES
C                KK INDICE DE LA NORMALE A L HYPERPLAN
C                  A:F=AF EST L HYPERPLAN DE TRAVAIL
C       SORTIES: DX8(8)  =  GRADIENT DE L'ENERGIE
C               D2X8(8,8) = HESSIEN DE L'ENERGIE
C               AN = VALEUR DE W (MODE = 0)
C
C -----------------------------------------------------------------
      COMMON/COMPOR/LOI,NBRCT,NDSD,NDSDE,CTES(100)
      COMMON/STOK9/E2,E15,E25,E3,XI1,XI2,XI16,C,FP,DL2
      COMMON/CONS1/C13,C23,C16,C43,C19,DIR(3)
      COMMON/CONS2/KAD
      DIMENSION F(9),DX(9),D2X(9,9),AC(9),CF(9),FP(9),DL(3),
     &    C(3,3),G(3,3),DCF(9,9),FC(3,3),DX8(8),D2X8(8,8),KAD(9)
      DOUBLE PRECISION F,DX,D2X,E2,E1COR,AN,DET,E3,E15,
     &                 E25,AC,CF,DL,DL2,DIR,C,G,EI1,XI1,XI2,YXD,
     &                 FANI,CTES,DCF,DET3,
     &                 FP,AF,XI3,DX8,D2X8,
     &                 X,Y,Z,C13,C23,C43,C16,C19,
     &                 FC,XK1,XK2,XK3,XK4,XK7,XKT,XK6T,
     &                 XI16,XI61
C
      NDIM  = 3
      NDIM2 = 9
C
C
C                     INITIALISATION
      IF (MODE.EQ.-1) THEN
          E2  = CTES(NDSDE)
          E3  = CTES(NDSD+NDSDE)
          E15 = E1COR*.5D0
          E25 =  E2*.5D0
      END IF
C
      NDIM3=3
      NDIM1=8
      IF (IEAXI.EQ.1) THEN
         NDIM3=2
         NDIM1=4
      ENDIF
C
C        CALCUL DE AN = W
C          ___________________
C
       IF(MODE.NE.1)THEN
C
C                CALCUL DE DET(F)
C                ----------------
C
      DET=DET3(IEAXI,NDIM,F)
      IF (DET.LT.0.) DET=1.D-21
      XI16=DET**C13
C
C            CALCUL DE FP=F*XI16
C
      DO 3 I=1,NDIM2
 3       FP(I)=F(I)*XI16
C
C                CALCUL DE C
C                -----------
C
      DO 2 I=1,NDIM3
         II=NDIM*(I-1)
         DO 20 J=I,NDIM3
            JJ=NDIM*(J-1)
            X=0.
            DO 200 K=1,NDIM3
               X=X+FP(II+K)*FP(JJ+K)
 200        CONTINUE
            C(I,J)=X
            C(J,I)=X
 20      CONTINUE
 2    CONTINUE
C
C             CALCUL DE DL2
C
               DL2=0.D0
               DO 6 I=1,NDIM3
                 X=0.
                  DO 60 J=1,NDIM3
                  X=X+C(I,J)*DIR(J)
 60               CONTINUE
               DL2=DL2+X*DIR(I)
 6             CONTINUE
C
      IF (IEAXI.NE.1) THEN
C
C             CALCUL DE TRACE(COF(TFPFP))
C              ________________________
C
      XI2=C(2,2)*C(3,3)-C(2,3)*C(3,2)+C(1,1)*C(3,3)-C(1,3)*C(3,1)+
     &     C(1,1)*C(2,2)-C(1,2)*C(2,1)
C
      ELSE
         C(3,3)=FP(9)*FP(9)
         XI2=(C(2,2)+C(1,1))*C(3,3)+C(1,1)*C(2,2)-C(1,2)*C(2,1)
C
         DL2=DL2+C(3,3)*DIR(3)*DIR(3)
C
      ENDIF
C
C             CALCUL DE TRACE(TFPFP)
C                __________________
                XI1=0.D0
                DO 5 I=1,NDIM
                 XI1=XI1+C(I,I)
 5                CONTINUE
C
C
C
C                CALCUL DE W
C                ___________
C
               X  = FANI(0,DL2)*E3
               AN = E15*(XI1-3.)+E25*(XI2-3.)+X*.5D0-AF*XI16
C
C
C               CALCUL DES DERIVEES
C                ----------------
       ELSE
C
C               CALCUL DE CONSTANTES
C               --------------------
C
C
      XI61=1./XI16
C
      XK1=E1COR+E2*XI1
      XK2=C23*E1COR+C43*E2*XI1
      XK3=2.*E2
      XK4=-C43*E2
C
      Y = FANI(1,DL2)*E3
      Z = FANI(2,DL2)*E3*2.
C
      XK7=C23*Y+C13*Z*DL2
      XKT=C13*(E1COR*XI1+XK3*XI2+Y*DL2-AF*XI16)
      XK6T=C19*(5.D0*E1COR*XI1+14.D0*E2*XI2+DL2*(5.D0*Y+Z*DL2)
     &       -4.D0*AF*XI16)
C
C                    CALCUL DE DL
C                    ------------
C
      DO 7 I=1,NDIM3
         X=0.D0
         DO 70 J=1,NDIM3
            JJ=NDIM*(J-1)
            X=X+FP(I+JJ)*DIR(J)
 70      CONTINUE
         DL(I)=X
 7    CONTINUE
C                CALCUL DE G
C                ----------------
C
                  DO 8 I=1,NDIM3
                     DO 80 J=I,NDIM3
                        X=0.D0
                        DO 800 K=1,NDIM3
                           K1=NDIM*(K-1)
                           X=X+FP(K1+I)*FP(K1+J)
 800                    CONTINUE
                        G(I,J)=X
                        G(J,I)=X
 80                  CONTINUE
 8                CONTINUE
C
C                CALCUL DE FC=GF
C                ---------------
C
      DO 15 I=1,NDIM3
         DO 15 J=1,NDIM3
            JJ=NDIM*(J-1)
            X=0.
            DO 150 K=1,NDIM3
 150            X=X+G(I,K)*FP(JJ+K)
            FC(I,J)=X
 15    CONTINUE
C
      DO 14 I=1,NDIM2
         DO 14 J=1,NDIM2
 14         DCF(I,J)=0.
C
      IF (IEAXI.NE.1) THEN
C
C                CALCUL DE CF=COF(F)
C                 ------------------
C
                     CF(1)=FP(5)*FP(9)-FP(6)*FP(8)
                     CF(2)=FP(6)*FP(7)-FP(4)*FP(9)
                     CF(3)=FP(4)*FP(8)-FP(5)*FP(7)
                     CF(4)=FP(3)*FP(8)-FP(2)*FP(9)
                     CF(5)=FP(1)*FP(9)-FP(3)*FP(7)
                     CF(6)=FP(2)*FP(7)-FP(1)*FP(8)
                     CF(7)=FP(2)*FP(6)-FP(3)*FP(5)
                     CF(8)=FP(3)*FP(4)-FP(1)*FP(6)
                     CF(9)=FP(1)*FP(5)-FP(2)*FP(4)
C
C        DERIVEE DE CF
C
      DCF(1,5)=FP(9)
      DCF(1,6)=-FP(8)
      DCF(1,8)=-FP(6)
      DCF(1,9)=FP(5)
      DCF(2,4)=-FP(9)
      DCF(2,6)=FP(7)
      DCF(2,7)=FP(6)
      DCF(2,9)=-FP(4)
      DCF(3,4)=FP(8)
      DCF(3,5)=-FP(7)
      DCF(3,7)=-FP(5)
      DCF(3,8)=FP(4)
      DCF(4,8)=FP(3)
      DCF(4,9)=-FP(2)
      DCF(5,7)=-FP(3)
      DCF(5,9)=FP(1)
      DCF(6,7)=FP(2)
      DCF(6,8)=-FP(1)
C
      ELSE
         CF(1)=FP(5)*FP(9)
         CF(2)=-FP(4)*FP(9)
         CF(3)=0.D0
         CF(4)=-FP(2)*FP(9)
         CF(5)=FP(1)*FP(9)
         CF(6)=0.D0
         CF(7)=0.D0
         CF(8)=0.D0
         CF(9)=FP(1)*FP(5)-FP(2)*FP(4)
C
         DCF(1,5)=FP(9)
         DCF(1,9)=FP(5)
         DCF(2,4)=-FP(9)
         DCF(2,9)=-FP(4)
         DCF(4,9)=-FP(2)
         DCF(5,9)=FP(1)
C
         DL(3)=FP(9)*DIR(3)
         G(3,3)=C(3,3)
         FC(3,3)=FP(9)*G(3,3)
         DX(9)=(XK1*FP(9)-E2*FC(3,3)+XKT*CF(9)+Y*DL(3)*DIR(3))*XI61
      D2X(9,9)=2.D0*CF(9)*(XK2*FP(9)+XK4*FC(3,3)+XK7*DL(3)*DIR(3))
     &         +E2*FP(9)*FP(9)+XK6T*CF(9)*CF(9)
     &         +XK1-E2*(C(3,3)+G(3,3))+Y*DIR(3)*DIR(3)
      D2X(1,9)=XK2*(CF(9)*FP(1)+CF(1)*FP(9))+XK3*FP(9)*FP(1)
     &           +XK4*(CF(9)*FC(1,1)+FC(3,3)*CF(1))+XK6T*CF(1)*CF(9)
     &       +XKT*DCF(1,9)+Z*DL(1)*DL(3)*DIR(1)*DIR(3)
     &           +XK7*(DL(1)*DIR(1)*CF(9)+DL(3)*DIR(3)*CF(1))
      D2X(9,1)=D2X(1,9)
      D2X(2,9)=XK2*(CF(9)*FP(2)+CF(2)*FP(9))+XK3*FP(9)*FP(2)
     &          +XK4*(CF(9)*FC(1,2)+FC(3,3)*CF(2))+XK6T*CF(2)*CF(9)
     &       +XKT*DCF(2,9)+Z*DL(2)*DL(3)*DIR(1)*DIR(3)
     &          +XK7*(DL(2)*DIR(1)*CF(9)+DL(3)*DIR(3)*CF(2))
      D2X(9,2)=D2X(2,9)
      D2X(4,9)=XK2*(CF(9)*FP(4)+CF(4)*FP(9))+XK3*FP(9)*FP(4)
     &          +XK4*(CF(9)*FC(1,2)+FC(3,3)*CF(4))+XK6T*CF(4)*CF(9)
     &       +XKT*DCF(4,9)+Z*DL(1)*DL(3)*DIR(2)*DIR(3)
     &          +XK7*(DL(1)*DIR(2)*CF(9)+DL(3)*DIR(3)*CF(4))
      D2X(9,4)=D2X(4,9)
      D2X(5,9)=XK2*(CF(9)*FP(5)+CF(5)*FP(9))+XK3*FP(9)*FP(5)
     &          +XK4*(CF(9)*FC(2,2)+FC(3,3)*CF(5))+XK6T*CF(5)*CF(9)
     &       +XKT*DCF(5,9)+Z*DL(2)*DL(3)*DIR(2)*DIR(3)
     &          +XK7*(DL(2)*DIR(2)*CF(9)+DL(3)*DIR(3)*CF(5))
      D2X(9,5)=D2X(5,9)
C
      ENDIF
C
C                CALCUL DE DX (*XI3**.33)
C                 ----------
C
C
                  DO 9 J=1,NDIM3
                        JJ=NDIM*(J-1)
                     DO 90 I=1,NDIM3
                        IJ=JJ+I
              DX(IJ)=(XK1*FP(IJ)-E2*FC(I,J)+XKT*CF(IJ)
     &               +Y*DL(I)*DIR(J))*XI61
 90                  CONTINUE
 9                CONTINUE
C
C                CALCUL DE D2X (*XI3**-.33)
C                  ------------
C
C
      DO 1 J=1,NDIM3
         JJ=NDIM*(J-1)
         DO 1 I=1,NDIM3
            IJ=I+JJ
            M=I
            N=J
            L=IJ
            IN=NDIM*(N-1)+I
            MJ=JJ+M
       D2X(IJ,L)=XK2*(CF(L)*FP(IJ)+CF(IJ)*FP(L))+XK3*FP(L)*FP(IJ)
     &           +XK4*(CF(L)*FC(I,J)+FC(M,N)*CF(IJ))
     &           +XK6T*CF(L)*CF(IJ)-E2*FP(IN)*FP(MJ)
     &            +XKT*DCF(IJ,L)
     &           +XK7*(DL(I)*DIR(J)*CF(L)+DL(M)*DIR(N)*CF(IJ))
     &           +Z*DL(I)*DL(M)*DIR(J)*DIR(N)
      D2X(IJ,L)=D2X(IJ,L)+XK1-E2*(C(N,J)+G(M,I))+Y*DIR(J)*DIR(J)
          IF (I.EQ.NDIM3) GOTO 11
          DO 10 M=I+1,NDIM3
             L=L+1
               MJ=JJ+M
       D2X(IJ,L)=XK2*(CF(L)*FP(IJ)+CF(IJ)*FP(L))+XK3*FP(L)*FP(IJ)
     &           +XK4*(CF(L)*FC(I,J)+FC(M,N)*CF(IJ))
     &           +XK6T*CF(L)*CF(IJ)-E2*FP(IN)*FP(MJ)
     &            +XKT*DCF(IJ,L)
     &           +XK7*(DL(I)*DIR(J)*CF(L)+DL(M)*DIR(N)*CF(IJ))
     &           +Z*DL(I)*DL(M)*DIR(J)*DIR(N)
             D2X(IJ,L)=D2X(IJ,L)-E2*G(M,I)
             D2X(L,IJ)=D2X(IJ,L)
 10       CONTINUE
 11       IF (J.EQ.NDIM3) GOTO 1
          DO 12 N=J+1,NDIM3
             NN=NDIM*(N-1)
            IN=NN+I
       L=NN
             DO 120 M=1,NDIM3
            MJ=JJ+M
                L=L+1
       D2X(IJ,L)=XK2*(CF(L)*FP(IJ)+CF(IJ)*FP(L))+XK3*FP(L)*FP(IJ)
     &           +XK4*(CF(L)*FC(I,J)+FC(M,N)*CF(IJ))
     &           +XK6T*CF(L)*CF(IJ)-E2*FP(IN)*FP(MJ)
     &            +XKT*DCF(IJ,L)
     &           +XK7*(DL(I)*DIR(J)*CF(L)+DL(M)*DIR(N)*CF(IJ))
     &           +Z*DL(I)*DL(M)*DIR(J)*DIR(N)
       IF (I.EQ.M) D2X(IJ,L)=D2X(IJ,L)-E2*C(N,J)+Y*DIR(J)*DIR(N)
                D2X(L,IJ)=D2X(IJ,L)
 120         CONTINUE
 12       CONTINUE
 1     CONTINUE
C
C
C         CALCUL DU GRADIENT ET DU HESSIEN SUR R8 EN ELIMINANT F(KK)
C
      X=1./AC(KK)
      Y=X*X
      DO 13 I=1,NDIM1
         DX8(I)=DX(KAD(I))-DX(KK)*AC(KAD(I))*X
         DO 130 J=1,NDIM1
      D2X8(I,J)=D2X(KAD(I),KAD(J))-(AC(KAD(I))*D2X(KK,KAD(J))+AC(KAD(J))
     &           *D2X(KAD(I),KK))*X
     &               +AC(KAD(I))*AC(KAD(J))*D2X(KK,KK)*Y
 130     CONTINUE
 13   CONTINUE
      ENDIF
      RETURN
       END
