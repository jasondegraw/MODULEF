      SUBROUTINE CONTRC(NE,NOE,NDIM,IEAXI,U,NU,F,G,ART,
     +                  E1,E2,NDSD,NOSUB,PHI,NNOD,NPOIN,
     +                  DETC,FCOMPO)
C *******************************************************************
C CE S.P EST APPELLE PAR CALCU ,MODULE GDEFIN. RESOLUTION PAR
C LAGRANGIEN AUGMENTE D UN PB D ELASTICITE NON LINEAIRE
C ...................................................................
C PROGRAMMEUR : PATRICK LE TALLEC
C -------------------------------------------------------------------
C     CALCUL DES CONTRAINTES DE CAUCHY ET DES EFFORTS NODAUX
C    STOCKAGE DES RESULTATS SUR ART(LL,IJ,L) ET U(NOE,NDIM+I)
C -------------------------------------------------------------------
       DOUBLE PRECISION U,F,G,ART,E1,E2,PHI,ERREUR,PREHYD,CTES,
     +  C3INV,PI3,EPS,RR,GR,A,AA,DET,DLAM,VPROP,DX,D2X,F1,
     +  GL,GD,VPROP1,BAA,DETC
      EXTERNAL FCOMPO
      DIMENSION PHI(NPOIN,NNOD,NDIM,*),U(NOE,*),GR(9),
     +          F(NPOIN,NDIM*NDIM,*),G(NPOIN,NDIM,*),
     +          ART(NPOIN,NDIM*NDIM,*),NU(NNOD,*),
     +          E1(NDSD),E2(NDSD),NOSUB(NE),DETC(NPOIN,NE)
       DIMENSION A(3,3),GL(3),VPROP(9),AA(6),DX(3),D2X(3,3),
     +            DLAM(3),VPROP1(3,3),BAA(3,3)
      COMMON /COMPOR/ LOI,NBRCT,NDSDT,NDSDE,CTES(100)
C                        CALCUL DE CONSTANTES ET INITIALISATION
C
      C3INV = 1.D0/3.D0
      PI3 = 4.D0*DATAN(1.D0)*C3INV
      DO 3 I=1,NOE
      DO 3 J=NDIM+1,2*NDIM
    3     U(I,J)=0.
      ERREUR = 0.D0
      NDIME  = NDIM - MIN(IEAXI,1)
C     ----------------
C     LOOP ON ELEMENTS
C     ----------------
      DO 1 L  =  1,NE
         NDSDE  =  NOSUB(L)
         RR     =  E1(NDSDE)
         DO 2 LL  =  1,NPOIN
            DET = 1.D0
C
C           CAS ISOTROPE ==> CALCUL DES CONTRAINTES PAR DIRICA
C
            IF (CTES(2*NDSD+NDSDE) .GT. .5) THEN
C
C              COMPUTE A  =  F
C              --------------------
               DO 10 I = 1,NDIM
               DO 10 J = 1,NDIM
                  IJ = (J-1)*NDIM+I
                  A(I,J) = F(LL,IJ,L)
   10          CONTINUE
C
C              COMPUTE AA,DET(A) AND DIAGONALIZE AA
C              ---------------------------------------
                IF (NDIM.EQ.3) THEN
                   AA(1) = A(1,1)**2+A(1,2)**2+A(1,3)**2
                   AA(2) = A(1,1)*A(2,1)+A(1,2)*A(2,2)+A(1,3)*A(2,3)
                   AA(3) = A(2,1)**2+A(2,2)**2+A(2,3)**2
                   AA(4) = A(1,1)*A(3,1)+A(1,2)*A(3,2)+A(1,3)*A(3,3)
                   AA(5) = A(2,1)*A(3,1)+A(2,2)*A(3,2)+A(2,3)*A(3,3)
                   AA(6) = A(3,1)**2+A(3,2)**2+A(3,3)**2
                   EPS  = 1E-8*(AA(1)+AA(3)+AA(6))
                   CALL VPM3D(AA,C3INV,PI3,EPS,DLAM,VPROP)
                ELSE
                   AA(1) = A(1,1)**2+A(1,2)**2
                   AA(2) = A(1,1)*A(2,1)+A(1,2)*A(2,2)
                   AA(3) = A(2,1)**2+A(2,2)**2
                   EPS  = 1E-10*(AA(1)+AA(3))
                   CALL VP2TRI(AA(1),AA(3),AA(2),EPS,DLAM,VPROP)
                END IF
C
C               CALCUL DES CONTRAINTES PRINCIPALES
C               =======================================
                DO 13 I = 1,NDIM
                   DLAM(I) = 0.
   13              GL(I) = G(LL,I,L)
                CALL FCOMPO(RR,DLAM,GL,F1,DX,D2X,INCOMP,-1)
                CALL FCOMPO(RR,DLAM,GL,F1,DX,D2X,0,1)
C
C               CALCULDU DETERMINANT
C
                IF( INCOMP.EQ.0) THEN
                   DO 15 I = 1,NDIM
   15                DET = DET*GL(I)
                END IF
C
C                CALCUL DE ART = VPROP*(GL*DX/DET)*TVPROP
C                -------------------------------------
                 DO 17 K = 1,NDIM
                    GD = GL(K)*DX(K)/DET
                    DO 17 I = 1,NDIM
                         VPROP1(I,K) = VPROP((K-1)*NDIM+I)*GD
   17            CONTINUE
C
                 DO 18 I = NDIM,1,-1
                    DO 180 J = 1,I
                        BAA(I,J) = 0.D0
                        DO 1800 K = 1,NDIM
 1800                  BAA(I,J)=BAA(I,J)+VPROP1(I,K)*VPROP((K-1)*NDIM+J)
  180               CONTINUE
C
                    DO 181 J = I+1,NDIM
  181               BAA(I,J) = BAA(J,I)
   18            CONTINUE
              END IF
C
C             CALCULER LES CONTRAINTES FAIBLES =(E1*GRADU -ART)
C             ====================================================
C
              CALL GRAD(L,LL,NOE,U,NU,GR,PHI,NNOD,NPOIN,NDIM,IEAXI)
              DO 19 I = 1,NDIM
                 GR(I+(I-1)*NDIM) = GR(I+(I-1)*NDIM)+1.D0
                 DO 19 J = 1,NDIM
                 IJ = (J-1)*NDIM+I
                 A(I,J) = RR*GR(IJ)-ART(LL,IJ,L)
   19         CONTINUE
C
C             ACTUALISATION DES EFFORTS NODAUX
C             ==================================
              DO 190 I=1,NNOD
                  NI=NU(I,L)
                  DO 190 J=1,NDIM
                  DO 190 K=1,NDIME
  190         U(NI,J+NDIM)=U(NI,J+NDIM)+DETC(LL,L)*PHI(LL,I,K,L)
     +                         *A(J,K)
              IF (IEAXI .NE. 0) THEN
                 DO 191 I =1,NNOD
                    NI = NU(I,L)
                    U(NI,NDIM+1) = U(NI,NDIM+1) + DETC(LL,L)*
     +                             PHI(LL,I,3,L)*A(3,3)
                    U(NI,NDIM+3) = U(NI,NDIM+3) - DETC(LL,L)*
     +                             PHI(LL,I,3,L)*A(1,3)
  191            CONTINUE
              END IF
C
C             CALCUL DES CONTRAINTES DE CAUCHY FAIBLES
C             --------------   A*F/DET   -------------
              DO 20 I = 1,NDIM
                 DO 200 J = 1,NDIM
                    VPROP1(I,J) = 0.D0
                    DO 2000 K = 1,NDIM
 2000               VPROP1(I,J) = VPROP1(I,J)+A(I,K)*F(LL,(K-1)*
     +                            NDIM+J,L)
                    VPROP1(I,J) = VPROP1(I,J)/DET
  200            CONTINUE
   20         CONTINUE
C
C             CAS ISOTROPE ==>AJOUTER LA PRESSION ET CALCUL D ERREUR
C             ------------------------------------------------------
              IF (CTES(2*NDSD+NDSDE) .GT. .5) THEN
                 PREHYD = 0.
                 DO 22 I = 1,NDIM
                    PREHYD = PREHYD + VPROP1(I,I) - BAA(I,I)
   22            CONTINUE
                 IF (INCOMP.EQ.0) PREHYD = 0.
                 DO 21 I = 1,NDIM
                    BAA(I,I) = BAA(I,I) + PREHYD * C3INV
                    DO 210 J = 1,NDIM
                      ERREUR = ERREUR + (VPROP1(I,J)/DET-BAA(I,J))**2
  210               ART(LL,(I-1)*NDIM+J,L) = BAA(I,J)
   21            CONTINUE
              ELSE
                 DO 23 I = 1,NDIM
                 DO 23 J = 1,NDIM
                    ART(LL,(I-1)*NDIM+J,L) = VPROP1(I,J)
   23            CONTINUE
              END IF
    2      CONTINUE
    1  CONTINUE
      WRITE(IINFO('I'),10001) ERREUR
10001 FORMAT(10X,'  ERREUR CONTRAINTE EN ZONE ISOTROPE: ',G15.6)
      END
