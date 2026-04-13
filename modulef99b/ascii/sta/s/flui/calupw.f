      SUBROUTINE CALUPW (US,UM,VISCOS)
C ******************************************************************
C
C BUT DU S.P. :
C -------------
C CALCULER LES VARIABLES AUXILIAIRES NECESSAIRES POUR LE DECENTRAGE
C
C PARAMETRES D'ENTREE :
C ---------------------
C X(3),Y(3)        : COORDONNEES DES SOMMETS DU TRIANGLE
C ANX,ANY,ATX,ATY  : NORMALES ET TANGENTES (CF. CALAUX)
C
C PARAMETRES DE SORTIE :
C ----------------------
C SCATGN           : PRODUITS SCALAIRES DES MEDIANES (NORMALISEES) AVEC
C                    LES NORMALES AN (CF. CALAUX)
C XL(K)            : 3.*LONGUEUR DU K-EME COTE
C VT1(2,K)         : COMPOSANTES DU VECTEUR VITESSE SUR LA K-EME MEDIANE
C                    *AL
C VT2(2,K)         : COMPOSANTES DU VECTEUR VITESSE SUR LA K-EME MEDIANE
C                    *(1.-AL)
C AL(2,3)          : PARAMETRE OPTIMAL DE DECENTRAGE.
C
C *******************************************************************
C PROGRAMMEUR : R. TOUZANI.   E.P.F.L.        MARS  1985.
C *******************************************************************
C
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
      REAL X,Y
C
      COMMON /COMMAT/ SCANN,SQANN,SCATN,SQATN,AIRE,USA,USCOT2,
     +                ANX,ANY,ATX,ATY,EPS,X,Y
      COMMON /UPWIND/ SCATGN(3,3),VT1(2,3),VT2(2,3),XL(3),AL(2,3)
C
      DIMENSION EPS(3),IP(3),IP1(3),X(3),Y(3),US(*),UM(*),XXL(3)
     +         ,SCANN(3,3),SQANN(3,3),SCATN(3,3),SQATN(3,3)
     +         ,USCOT2(3),ATX(3),ATY(3),ANX(3),ANY(3),RE(2)
C
      PARAMETER (ZERO=0.D0,DEMI=0.5D0,UN=1.D0,TROIS=3.D0
     +          ,CINQ=5.D0,A1=-0.034D0,A2=0.33D0)
      DATA IP/2,3,1/,IP1/3,1,2/
C
      DO 10 K=1,3
        XXL(K) = UN/SQRT(TROIS*USCOT2(K))
        XL(K) = TROIS*XXL(K)
        DET = SCATN(IP(K),IP1(K))*EPS(IP(K))
        VT1(1,K) = (UM(K)*SCATN(K,IP(K))
     +           + (US(IP(K))-US(K))*SCANN(K,IP(K)))/DET/XXL(K)
        VT1(2,K) = (UM(K)*SCATN(K,IP1(K))
     +           + (US(IP(K))-US(K))*SCANN(K,IP1(K)))/DET/XXL(K)
        VT2(1,K) = ZERO
        VT2(2,K) = ZERO
        DO 10 L=1,3
        SCATGN(K,L) = -SCATN(IP1(K),L)*EPS(IP1(K))
   10 CONTINUE
C
C ------ CALCUL DU COEFFICIENT OPTIMAL DE DECENTRAGE
C
      DO 40 K=1,3
        AL(1,K) = ZERO
        AL(2,K) = ZERO
        RE(1) = DEMI*VT1(1,K)*XXL(IP1(K))/VISCOS
        RE(2) = DEMI*VT1(2,K)*XXL(IP (K))/VISCOS
C
        DO 41 I=1,2
          IF (RE(I) .GT. ZERO) THEN
            IF (RE(I) .LT. CINQ) THEN
              AL(I,K) = RE(I)*(A1*RE(I) + A2)
            ELSE
              AL(I,K) = UN - UN/RE(I)
            ENDIF
          ENDIF
   41   CONTINUE
C
        VT2(1,K) = VT1(1,K)*(UN - AL(1,K))
        VT2(2,K) = VT1(2,K)*(UN - AL(2,K))
        VT1(1,K) = VT1(1,K)*AL(1,K)
        VT1(2,K) = VT1(2,K)*AL(2,K)
   40 CONTINUE
      END
