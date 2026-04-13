      SUBROUTINE ERQ15D(NOCAL,LOPT,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,X,Y,
     +                  SUR,LSUR,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE RIGIDITE DE L ELEMENT QUADQ15D
C ---   ELASTIQUE (QUAD Q1 5 INCONNUES).
C PARAMETRES D ENTREE :
C ---------------------
C NOCAL  : 1 POUR LE PREMIER PASSAGE , 2 ENSUITE
C LOPT   : OPTION DE TRAITEMENT DE L ELEMENT
C             LOPT>2      ISOTROPE DEFORMATIONS PLANES
C             0<LOPT<=2   ISOTROPE CONTRAINTES PLANES
C             -2<=LOPT<0  ORTHOTROPE
C             LOPT<-2     ANISOTROPE
C                LOPT MULTIPLE DE 2         INTEGRATION EXACTE
C                LOPT MULTIPLE DE 2 PLUS 1  INTEGRATION REDUITE
C                |LOPT|>20 TRAITEMENT S.P.UTILISATEURS
C NMMAST : NBRE DE MOTS DE LA MATRICE
C NTYTA  : TYPE DE LA MATRICE (5:REELLE DOUBLE PRECISION)
C NINDI  : NBRE D INDICES (1)
C NSTOC  : CODE DE STOCKAGE (1:SYMETRIQUE)
C NDSDE  : NO DU SOUS-DOMAINE DE L ELEMENT
C X,Y    : COORDONNEES DES POINTS DE L ELEMENT
C SUR    : MATRICE D ELASTICITE ET EPAISSEUR SI LOPT<0
C          MODULE DE YOUNG , COEFF DE POISSON ET EPAISSEUR SI LOPT>0
C LSUR   : NBRE DE MOTS DU TABLEAU SUR
C PARAMETRES RESULTATS :
C ----------------------
C AE    : MATRICE DE RIGIDITE DE L ELEMENT. SEULE LA PARTIE SUPERIEURE
C         DE HAUT EN BAS ET DE GAUCHE A DROITE EST STOCKEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.TUPINIER LYON MAI 84
C ....................................................................
      DIMENSION X(*),Y(*)
      DOUBLE PRECISION AE(*),SUR(*),ELAS(5,5),DELTA(5),DF(2,2,5),
     +                 VPQ1,DPQ1,POIS(5),DEFOF(3,4),AUX(4,3),XG,YG,
     +                 DEFOC(2,4),ELAF(3,3),GF(4,4),G11(2,2),G12(2,2),
     +                 G22(2,2),DFINV(2,2,5),A1(16),A2(2,4),H,T1,T2,
     +                 ELAM(3,3),GM(4,4),H11(2,2),H12(2,2),H22(2,2),
     +                 G21(2,2),H21(2,2)
      INTEGER IJT
      COMMON/THELA0/INV,INDICS,INL,INP,DELTA,DFINV,NWW(970)
      COMMON/CARQ15/VPQ1(4,5),DPQ1(2,4,5),IJT(20)
      DATA DEFOF/1.D+00,4*0.D+00,1.D+00,2*0.D+00,1.D+00,0.D+00,1.D+00,
     +           0.D+00/
      DATA DEFOC/1.D+00,2*0.D+00,2*1.D+00,2*0.D+00,1.D+00/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC=1
      NMMAST= 210*NBREMO
      IF (NOCAL-1) 1,1,15
    1 NINDI=1
      LSUR=7*NBREMO
      IF (LOPT.EQ.(-3).OR.LOPT.EQ.(-4)) LSUR=11*NBREMO
      AL=0.5D+00*(1.D+00-1.D+00/DSQRT(3.D+00))
      BT=0.5D+00*(1.D+00+1.D+00/DSQRT(3.D+00))
      VPQ1(1,1)=BT*BT
      VPQ1(1,2)=1.D+00/6.D+00
      VPQ1(1,3)=AL*AL
      VPQ1(1,4)=1.D+00/6.D+00
      DO 5 I=2,4
         VPQ1(I,1)=VPQ1(I-1,4)
         DO 3 J=2,4
            VPQ1(I,J)=VPQ1(I-1,J-1)
    3    CONTINUE
    5 CONTINUE
      DO 7 I=1,4
         VPQ1(I,5)=0.25D+00
    7 CONTINUE
      DPQ1(1,2,1)=BT
      DPQ1(1,2,2)=BT
      DPQ1(1,2,3)=AL
      DPQ1(1,2,4)=AL
      DPQ1(1,2,5)=0.5D+00
      DPQ1(1,3,1)=AL
      DPQ1(1,3,2)=AL
      DPQ1(1,3,3)=BT
      DPQ1(1,3,4)=BT
      DPQ1(1,3,5)=0.5D+00
      DPQ1(2,3,1)=AL
      DPQ1(2,3,2)=BT
      DPQ1(2,3,3)=BT
      DPQ1(2,3,4)=AL
      DPQ1(2,3,5)=0.5D+00
      DPQ1(2,4,1)=BT
      DPQ1(2,4,2)=AL
      DPQ1(2,4,3)=AL
      DPQ1(2,4,4)=BT
      DPQ1(2,4,5)=0.5D+00
      DO 10 I=1,5
         DPQ1(1,1,I)=-DPQ1(1,2,I)
         DPQ1(1,4,I)=-DPQ1(1,3,I)
         DPQ1(2,1,I)=-DPQ1(2,4,I)
         DPQ1(2,2,I)=-DPQ1(2,3,I)
   10 CONTINUE
      DO 12 I=1,4
         I1=5*(I-1)
         IJT(I)=1+I1
         IJT(I+4)=2+I1
         IJT(I+8)=3+I1
         IJT(I+12)=4+I1
         IJT(I+16)=5+I1
   12 CONTINUE
      RETURN
C
C CALCUL DU JACOBIEN DE LA TRANSFORMATION
C
   15 LOP1=IABS(LOPT)
      LOP=MOD(LOP1,2)
C
      IF (INDICS) 20,20,60
   20 CALL AZEROD(2,2,5,DF)
      DO 40 L=1,5
         DO 35 I=1,2
            DO 30 N=1,4
               DF(I,1,L)=DF(I,1,L)+DPQ1(I,N,L)*X(N)
               DF(I,2,L)=DF(I,2,L)+DPQ1(I,N,L)*Y(N)
   30       CONTINUE
   35    CONTINUE
   40 CONTINUE
      DO 50 L=1,5
         DELTA(L)=DF(1,1,L)*DF(2,2,L)-DF(1,2,L)*DF(2,1,L)
         DFINV(1,1,L)=DF(2,2,L)
         DFINV(1,2,L)=-DF(1,2,L)
         DFINV(2,1,L)=-DF(2,1,L)
         DFINV(2,2,L)=DF(1,1,L)
   50 CONTINUE
      INDICS=1
   60 CONTINUE
C
C CALCUL DES COORDONNEES DU BARYCENTRE
      IF (LOP1.LT.20) GOTO 65
      XG=DBLE(X(1)+X(2)+X(3)+X(4))/4.D+00
      YG=DBLE(Y(1)+Y(2)+Y(3)+Y(4))/4.D+00
      LVAL=3
      IF (LOPT.LE.0) LVAL=7
      NCOMP=1
      Z=0.
      CALL SPELAS(NDSDE,XG,YG,Z,LVAL,NCOMP,SUR)
C
C CALCUL DES COEFFICIENTS D ELASTICITE
   65 DO 70 I=1,4
         POIS(I)=0.25D+00
   70 CONTINUE
      POIS(5)=1.D+00
      CALL ELAQ1H(SUR,LOPT,ELAS,H)
      DO 85 I=1,3
         DO 80 J=1,3
            ELAF(I,J)=ELAS(I,J)
   80    CONTINUE
   85 CONTINUE
      CALL AZEROD(1,1,210,AE)
C
C CALCUL DE LA MATRICE DE FLEXION
C
      CALL TABAWD(4,3,DEFOF,ELAF,GF,AUX,1)
      DO 90 I=1,2
         I1=I+2
         DO 90 J=1,2
            J1=J+2
            G11(I,J)=GF(I,J)
            G12(I,J)=GF(I,J1)
            G21(J,I)=GF(I,J1)
            G22(I,J)=GF(I1,J1)
   90 CONTINUE
      IF (LOPT.EQ.(-3).OR.LOPT.EQ.(-4)) GOTO 95
      T1=12.D+00/(H*H)
      DO 92 I=1,2
         DO 92 J=1,2
            H11(I,J)=G11(I,J)*T1
            H12(I,J)=G12(I,J)*T1
            H21(J,I)=G12(I,J)*T1
            H22(I,J)=G22(I,J)*T1
   92 CONTINUE
      GOTO 105
   95 ELAM(1,1)=SUR(8)*H
      ELAM(1,2)=SUR(9)*H
      ELAM(2,1)=ELAM(1,2)
      ELAM(2,2)=SUR(10)*H
      ELAM(3,3)=SUR(11)*H
      CALL TABAWD(4,3,DEFOF,ELAM,GM,AUX,1)
      DO 100 I=1,2
         I1=I+2
         DO 100 J=1,2
            J1=J+2
            H11(I,J)=GM(I,J)
            H12(I,J)=GM(I,J1)
            H22(I,J)=GM(I1,J1)
  100 CONTINUE
C
  105 DO 160 L=1,4
         T2=POIS(L)/DABS(DELTA(L))
         CALL AB0D(2,2,4,DFINV(1,1,L),DPQ1(1,1,L),A2)
         I=1
         I4=1
         CALL TABAYD(4,2,A2,H11,A1,AUX,1)
         GOTO 115
  110    CALL TABAYD(4,2,A2,H22,A1,AUX,1)
  115    I1=4*(I4-1)
         DO 125 I2=1,4
            I3=IJT(I1+I2)
            DO 120 J2=I2,4
               J3=IJT(I1+J2)
               K=J3*(J3-1)/2+I3
               IJ2=J2*(J2-1)/2+I2
               AE(K)=AE(K)+A1(IJ2)*T2
  120       CONTINUE
  125    CONTINUE
         I=I+1
         IF (I-4) 126,126,130
  126    I4=I4+2
         IF (I4-4) 127,128,129
  127    CALL TABAYD(4,2,A2,G11,A1,AUX,1)
         GOTO 115
  128    CALL TABAYD(4,2,A2,G22,A1,AUX,1)
         GOTO 115
  129    I4=2
         GOTO 110
  130    I=1
         J=2
         CALL TABAWD(4,2,A2,H12,A1,AUX,1)
  132    I3=4*(I-1)
         J3=4*(J-1)
         DO 155 I1=1,4
            I2=IJT(I1+I3)
            DO 150 J1=I1,4
               J2=IJT(J1+J3)
               IF (J2-I2) 140,135,135
  135          K=J2*(J2-1)/2+I2
               GOTO 145
  140          K=I2*(I2-1)/2+J2
  145          IJ2=4*(J1-1)+I1
               AE(K)=AE(K)+A1(IJ2)*T2
  150       CONTINUE
  155    CONTINUE
         I=I+1
         GOTO (132,156,157,158,160) I
 156     J = 1
         CALL TABAWD(4,2,A2,H21,A1,AUX,1)
         GOTO 132
 157     J=4
         CALL TABAWD(4,2,A2,G12,A1,AUX,1)
         GOTO 132
 158     J=3
         CALL TABAWD(4,2,A2,G21,A1,AUX,1)
         GOTO 132
  160 CONTINUE
C
C CALCUL DU CISAILLEMENT
      IF (LOP-1) 170,165,165
  165 NPPI=5
      NDPI=5
      GOTO 172
  170 NPPI=1
      NDPI=4
C
  172 G11(1,1)=ELAS(4,4)
      G11(2,2)=ELAS(5,5)
      DO 245 L=NPPI,NDPI
         T=DABS(DELTA(L))
         I=3
         DO 175 I1=1,4
            DO 174 J=I1,4
               IJ=J*(J-1)/2+I1
               A1(IJ)=POIS(L)*VPQ1(I1,L)*VPQ1(J,L)*G11(1,1)
  174       CONTINUE
  175    CONTINUE
         GOTO 195
  180    DO 185 I1=1,4
            DO 182 J=I1,4
               IJ=J*(J-1)/2+I1
               A1(IJ)=POIS(L)*VPQ1(I1,L)*VPQ1(J,L)*G11(2,2)
  182       CONTINUE
  185    CONTINUE
         GOTO 195
  190    T=POIS(L)/T
         CALL AB0D(2,2,4,DFINV(1,1,L),DPQ1(1,1,L),A2)
         CALL TABAYD(4,2,A2,G11,A1,AUX,1)
  195    I1=4*(I-1)
         DO 205 I2=1,4
            I3=IJT(I1+I2)
            DO 200 J2=I2,4
               J3=IJT(J2+I1)
               K=J3*(J3-1)/2+I3
               IJ2=J2*(J2-1)/2+I2
               AE(K)=AE(K)+T*A1(IJ2)
  200       CONTINUE
  205    CONTINUE
         I=I+1
         IF (I-5) 180,190,210
  210    I=3
         T=DABS(DELTA(L))/DELTA(L)
  215    I1=4*(I-1)
         I4=I-2
         DO 240 I2=1,4
            I3=IJT(I1+I2)
            DO 235 J2=1,4
               J3=IJT(J2+16)
               IF (J3-I3) 220,225,225
  220          K=I3*(I3-1)/2+J3
               GOTO 230
  225          K=J3*(J3-1)/2+I3
  230          AE(K)=AE(K)+T*G11(I4,I4)*VPQ1(I2,L)*A2(I4,J2)*POIS(L)
  235       CONTINUE
  240    CONTINUE
         I=I+1
         IF (I-4) 215,215,245
  245 CONTINUE
      END
