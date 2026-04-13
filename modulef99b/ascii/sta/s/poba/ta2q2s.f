      SUBROUTINE TA2Q2S(POIB,POIS,PP2S,VP2S,DP2S,PB2S,DB2S,DPQ1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES POLYNOMES DE BASE DE Q2 SERENDIP ET DE LEUR DERIVEES
C ---   AUX POINTS D INTEGRATION NUMERIQUE DE GAUSS POUR UN ELEMENT
C       ELASTIQUE
C
C PARAMETRES RESULTATS :
C ----------------------
C       POIB : POIDS DES POINTS D INTEGRATION POUR UNE ARETE
C       POIS : POIDS DES POINTS D INTEGRATION POUR UN QUADRANGLE
C       PP2S : PRODUITS DES POLYNOMES DE Q2' AUX POINTS D INTEGRATION
C       VP2S : VALEURS DES POLYNOMES DE Q2' AUX POINTS D INTEGRATION
C       DP2S : DERIVEES DES POLYNOMES DE Q2' AUX POINTS D INTEGRATION
C       PB2S : POLYNOMES DE Q2' AUX POINTS D INTEGRATION POUR UNE ARETE
C       DB2S : DERIVEES DES POLYNOMES DE Q2' AUX POINTS D INTEGRATION
C       DPQ1 : DERIVEES DES POLYNOMES DE BASE DE Q1 AUX POINTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.TUPINIER
C  ...................................................................
      DOUBLE PRECISION P(3,3,8),DPX(3,3,8),DPY(3,3,8),PM(5,5),X(5),
     +       XX(13),YY(13),PP2S(36, *),VP2S(8, *),DP2S(2,8, *),
     +       PB2S(3,*),DB2S(3,*),VAPXY,Y,POIB(*),POIS( *),Q1(2,2,4),
     +       DXQ1(2,2,4),DYQ1(2,2,4),DPQ1(2,4, *)
C
C      NBPOLY=8
C      NPI=13
C POIDS DES POINTS D INTEGRATION
      POIB(1)=5.D+00/18.D+00
      POIB(2)=POIB(1)
      POIB(3)=4.D+00/9.D+00
      POIB(4)=0.5D+00
      POIB(5)=0.5D+00
      POIS(1)=POIB(1)**2
      POIS(2)=POIS(1)
      POIS(3)=POIS(1)
      POIS(4)=POIS(1)
      POIS(5)=POIB(1)*POIB(3)
      POIS(6)=POIS(5)
      POIS(7)=POIS(5)
      POIS(8)=POIS(5)
      POIS(9)=POIB(3)**2
      POIS(10)=0.25D+00
      POIS(11)=0.25D+00
      POIS(12)=0.25D+00
      POIS(13)=0.25D+00
C
C COORDONNEES DES POINTS D INTEGRATION
      XX(1)=0.5D+00*(1.D+00-DSQRT(0.6D+00))
      XX(2)=0.5D+00*(1.D+00+DSQRT(0.6D+00))
      XX(3)=XX(2)
      XX(4)=XX(1)
      XX(5)=0.5D+00
      XX(6)=XX(2)
      XX(7)=0.5D+00
      XX(8)=XX(1)
      XX(9)=0.5D+00
      XX(10)=0.5D+00*(1.D+00-1.D+00/DSQRT(3.D+00))
      XX(11)=0.5D+00*(1.D+00+1.D+00/DSQRT(3.D+00))
      XX(12)=XX(11)
      XX(13)=XX(10)
      X(1)=XX(1)
      X(2)=XX(2)
      X(3)=XX(5)
      X(4)=XX(10)
      X(5)=XX(11)
C
      YY(1)=XX(1)
      YY(2)=XX(1)
      YY(3)=XX(2)
      YY(4)=XX(2)
      YY(5)=XX(1)
      YY(6)=0.5D+00
      YY(7)=XX(2)
      YY(8)=0.5D+00
      YY(9)=0.5D+00
      YY(10)=XX(10)
      YY(11)=XX(10)
      YY(12)=XX(11)
      YY(13)=XX(11)
      Y=0.D+00
C
C P(I,J,K) : COEFF DE X**(J-1)Y**(K-1)  DANS PI
C
      NP=8
      ND=3
      CALL AZEROD(ND,ND,NP,P)
      P(1,1,1)=1.D+00
      P(2,1,1)=-3.D+00
      P(1,2,1)=-3.D+00
      P(2,2,1)=5.D+00
      P(3,1,1)=2.D+00
      P(1,3,1)=2.D+00
      P(3,2,1)=-2.D+00
      P(2,3,1)=-2.D+00
      P(2,1,2)=-1.D+00
      P(2,2,2)=-1.D+00
      P(3,1,2)=2.D+00
      P(3,2,2)=-2.D+00
      P(2,3,2)=2.D+00
      P(2,2,3)=-3.D+00
      P(3,2,3)=2.D+00
      P(2,3,3)=2.D+00
      P(1,2,4)=-1.D+00
      P(2,2,4)=-1.D+00
      P(1,3,4)=2.D+00
      P(3,2,4)=2.D+00
      P(2,3,4)=-2.D+00
      P(2,1,5)=4.D+00
      P(2,2,5)=-4.D+00
      P(3,1,5)=-4.D+00
      P(3,2,5)=4.D+00
      P(2,2,6)=4.D+00
      P(2,3,6)=-4.D+00
      P(2,2,7)=4.D+00
      P(3,2,7)=-4.D+00
      P(1,2,8)=4.D+00
      P(2,2,8)=-4.D+00
      P(1,3,8)=-4.D+00
      P(2,3,8)=4.D+00
      CALL AZEROD(2,2,4,Q1)
      Q1(1,1,1)=1.D+00
      Q1(2,1,1)=-1.D+00
      Q1(1,2,1)=-1.D+00
      Q1(2,2,1)=1.D+00
      Q1(2,1,2)=1.D+00
      Q1(2,2,2)=-1.D+00
      Q1(2,2,3)=1.D+00
      Q1(1,2,4)=1.D+00
      Q1(2,2,4)=-1.D+00
C
C CALCUL DES COEFF DES DERIVEES DPX ET DPY
C
      DO 10 I=1,8
         NODERI=1
         CALL PN2DDE(NODERI,ND,P(1,1,I),DPX(1,1,I))
         NODERI=2
         CALL PN2DDE(NODERI,ND,P(1,1,I),DPY(1,1,I))
   10 CONTINUE
      DO 20 I=1,4
         CALL PN2DDE(1,2,Q1(1,1,I),DXQ1(1,1,I))
         CALL PN2DDE(2,2,Q1(1,1,I),DYQ1(1,1,I))
   20 CONTINUE
C
C CALCUL DE PP2S(I,J,K)=POIS(K)*P(I,K)*P(J,K)
C
      NPOUQI=1
      NR=5
      DO 50 I=1,8
         DO 40 J=I,8
            CALL PN2DPR(NPOUQI,ND,P(1,1,I),NPOUQI,ND,P(1,1,J),NR,PM)
            L=J*(J-1)/2+I
            DO 30 K=1,13
               CALL PN2DVA(NR,PM,XX(K),YY(K),VAPXY)
               PP2S(L,K)=POIS(K)*VAPXY
   30       CONTINUE
   40    CONTINUE
   50 CONTINUE
C
C CALCUL DE VP2S(I,K)=POIS(K)*P(I,K)
C
      DO 80 I=1,8
         DO 70 K=1,13
            CALL PN2DVA(ND,P(1,1,I),XX(K),YY(K),VAPXY)
            VP2S(I,K)=POIS(K)*VAPXY
   70    CONTINUE
   80 CONTINUE
C
C CALCUL DE DP2S(1,I,K)=DPX(I,K)
C
      DO 110 I=1,8
         DO 100 K=1,13
            CALL PN2DVA(ND,DPX(1,1,I),XX(K),YY(K),VAPXY)
            DP2S(1,I,K)=VAPXY
  100    CONTINUE
  110 CONTINUE
C
C CALCUL DE DP2S(2,I,K)=DPY(I,K)
C
      DO 140 I=1,8
         DO 130 K=1,13
            CALL PN2DVA(ND,DPY(1,1,I),XX(K),YY(K),VAPXY)
            DP2S(2,I,K)=VAPXY
  130    CONTINUE
  140 CONTINUE
C
C CALCUL DE PB2S(I,K) ET DB2S(I,K) VALEURS DE PI ET DPI AU BORD
C
      J=1
      DO 170 I=1,3
         J=J+I*(I-1)/2
         DO 160 K=1,5
            CALL PN2DVA(ND,P(1,1,J),X(K),Y,VAPXY)
            PB2S(I,K)=VAPXY*POIB(K)
            CALL PN2DVA(ND,DPX(1,1,J),X(K),Y,VAPXY)
            DB2S(I,K)=VAPXY
  160    CONTINUE
  170 CONTINUE
C
C CALCUL DE DPQ1(I,K) VALEURS DES DERIVEES DES POLYNOMES DE BASE Q1
C
      DO 190 I=1,4
         DO 180 K=1,13
            CALL PN2DVA(2,DXQ1(1,1,I),XX(K),YY(K),VAPXY)
            DPQ1(1,I,K)=VAPXY
            CALL PN2DVA(2,DYQ1(1,1,I),XX(K),YY(K),VAPXY)
            DPQ1(2,I,K)=VAPXY
  180    CONTINUE
  190 CONTINUE
C
      END
