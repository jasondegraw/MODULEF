      SUBROUTINE ERQ25X(NTYP,NPE,LOPT,NDSDE,X,Y,SUR,POIS,PP2S,VP2S,
     +                  DP2S,DPQ1,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR D UN ELEMENT
C ---   QUADQ25D OU QUADQ25C (QUAD Q2 5 INCONNUES PLAQUE)
C PARAMETRES D ENTREE :
C ---------------------
C NTYP   : TYPE DE L ELEMENT , 0 : DROIT , 1 : COURBE
C NPE    : NBRE DE POINTS DE L ELEMENT
C LOPT   : OPTION DE TRAITEMENT DE L ELEMENT
C NDSDE  : NO DU SOUS-DOMAINE DE L ELEMENT
C X,Y    : COORDONNEES DES POINTS DE L ELEMENT
C SUR    : MATRICE D ELASTICITE ET EPAISSEUR SI LOPT<0
C          MODULE DE YOUNG , COEFF DE POISSON ET EPAISSEUR SI LOPT>0
C POIS   : POIDS DES POINTS D INTEGRATION
C DP2S   : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q'2
C          AUX POINTS D INTEGRATION
C VP2S   : VALEURS DES POLYNOMES DE BASE DE Q'2 AUX POINTS D INTEGRAT.
C PP2S   : VALEURS DES PRODUITS DES POLYNOMES DE BASE DE Q'2
C          AUX POINTS D INTEGRATION
C DPQ1   : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q1
C          AUX POINTS D INTEGRATION
C PARAMETRES RESULTATS :
C ----------------------
C AE    : MATRICE ELEMENTAIRE DE RAIDEUR STOCKEE SOUS FORME SYMETRIQUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.TUPINIER LYON MAI 84
C ....................................................................
      DIMENSION X(*),Y(*)
      INTEGER IJT(40)
      DOUBLE PRECISION AE(*),SUR(*),ELAS(5,5),DELTA(13),DF(2,2,13),
     +                 DP2S(2,8, *),VP2S(8, *),PP2S(36, *),DPQ1(2,4, *),
     +                 POIS( *),DEFOF(3,4),DEFOC(2,4),ELAF(3,3),XG,YG,
     +                 DFINV(2,2,13),GF(4,4),G11(2,2),G12(2,2),G22(2,2),
     +                 A1(64),A2(2,8),T,H,T1,T2,AUX1(4,3),AUX(8,2),
     +                 ELAM(3,3),GM(4,4),H11(2,2),H12(2,2),H22(2,2)
      COMMON/THELA0/INV,INDICS,INL,INP,DELTA,DFINV,IJT,NWW(850)
      DATA DEFOF/1.D+00,4*0.D+00,1.D+00,2*0.D+00,1.D+00,0.D+00,1.D+00,
     +           0.D+00/
      DATA DEFOC/1.D+00,2*0.D+00,2*1.D+00,2*0.D+00,1.D+00/
C
C CALCUL DU JACOBIEN DE LA TRANSFORMATION
C
      LOP1=IABS(LOPT)
      LOP=MOD(LOP1,3)
      IF (LOP-1) 10,5,5
    5 NPPI=1
      NDPI=13
      GOTO 15
   10 NPPI=1
      NDPI=9
   15 CONTINUE
C
      IF (INDICS) 20,20,75
   20 CALL AZEROD(2,2,13,DF)
      IF (NTYP) 25,25,45
   25 DO 40 L=NPPI,NDPI
         DO 35 I=1,2
            DO 30 N=1,NPE
               DF(I,1,L)=DF(I,1,L)+DPQ1(I,N,L)*X(N)
               DF(I,2,L)=DF(I,2,L)+DPQ1(I,N,L)*Y(N)
   30       CONTINUE
   35    CONTINUE
   40 CONTINUE
      GOTO 65
   45 DO 60 L=NPPI,NDPI
         DO 55 I=1,2
            DO 50 N=1,NPE
               DF(I,1,L)=DF(I,1,L)+DP2S(I,N,L)*X(N)
               DF(I,2,L)=DF(I,2,L)+DP2S(I,N,L)*Y(N)
   50       CONTINUE
   55    CONTINUE
   60 CONTINUE
   65 DO 68 L=NPPI,NDPI
         DELTA(L)=DF(1,1,L)*DF(2,2,L)-DF(1,2,L)*DF(2,1,L)
         DFINV(1,1,L)=DF(2,2,L)
         DFINV(1,2,L)=-DF(1,2,L)
         DFINV(2,1,L)=-DF(2,1,L)
         DFINV(2,2,L)=DF(1,1,L)
   68 CONTINUE
C PERMUTATION
      DO 70 I=1,8
         I1=5*(I-1)
         IJT(I)=1+I1
         IJT(I+8)=2+I1
         IJT(I+16)=3+I1
         IJT(I+24)=4+I1
         IJT(I+32)=5+I1
   70 CONTINUE
      INDICS=1
C
C SI TRAITEMENT PAR S.P. UTILISATEURS
   75 IF (LOP1.LT.20) GOTO 85
      IF (NTYP) 77,77,80
   77 XG=DBLE(X(1)+X(2)+X(3)+X(4))/4.D+00
      YG=DBLE(Y(1)+Y(2)+Y(3)+Y(4))/4.D+00
      GOTO 82
   80 XG=-DBLE(X(1)+X(2)+X(3)+X(4))/4.D+00
     +   +DBLE(X(5)+X(6)+X(7)+X(8))/2.D+00
      YG=-DBLE(Y(1)+Y(2)+Y(3)+Y(4))/4.D+00
     +   +DBLE(Y(5)+Y(6)+Y(7)+Y(8))/2.D+00
   82 Z=0.
      NCOMP=1
      LVAL=3
      IF(LOPT.LT.0) LVAL=7
      CALL SPELAS(NDSDE,XG,YG,Z,LVAL,NCOMP,SUR)
C
C CALCUL DES COEFFICIENTS D ELASTICITE
   85 CALL ELAPLH(SUR,LOPT,ELAS,H)
      DO 90 I=1,3
         DO 87 J=1,3
            ELAF(I,J)=ELAS(I,J)
   87    CONTINUE
   90 CONTINUE
      CALL AZEROD(1,1,820,AE)
C
C CALCUL DE LA MATRICE DE FLEXION
C
      CALL TABAWD(4,3,DEFOF,ELAF,GF,AUX1,1)
      DO 92 I=1,2
         I1=I+2
         DO 92 J=1,2
            J1=J+2
            G11(I,J)=GF(I,J)
            G12(I,J)=GF(I,J1)
            G22(I,J)=GF(I1,J1)
   92 CONTINUE
      IF (LOPT.NE.(-4).OR.LOPT.NE.(-5).OR.LOPT.NE.(-6)) GOTO 94
      T1=12.D+00/(H*H)
      DO 93 I=1,2
         DO 93 J=1,2
            H11(I,J)=G11(I,J)*T1
            H12(I,J)=G12(I,J)*T1
            H22(I,J)=G22(I,J)*T1
   93 CONTINUE
      GOTO 97
   94 ELAM(1,1)=SUR(8)*H
      ELAM(1,2)=SUR(9)*H
      ELAM(2,1)=ELAM(1,2)
      ELAM(2,2)=SUR(10)*H
      ELAM(3,3)=SUR(11)*H
      CALL TABAWD(4,3,DEFOF,ELAM,GM,AUX,1)
      DO 95 I=1,2
         I1=I+2
         DO 95 J=1,2
            J1=J+2
            H11(I,J)=GM(I,J)
            H12(I,J)=GM(I,J1)
            H22(I,J)=GM(I1,J1)
   95 CONTINUE
C
   97 IF (LOP-1) 105,102,100
  100 NDPI=9
      GOTO 105
  102 NPPI=10
  105 CONTINUE
      DO 160 L=NPPI,NDPI
         T2=POIS(L)/DABS(DELTA(L))
         CALL AB0D(2,2,8,DFINV(1,1,L),DP2S(1,1,L),A2)
         I=1
         I4=1
         CALL TABAYD(8,2,A2,H11,A1,AUX,1)
         GOTO 115
  110    CALL TABAYD(8,2,A2,H22,A1,AUX,1)
  115    I1=8*(I4-1)
         DO 125 I2=1,8
            I3=IJT(I1+I2)
            DO 120 J2=I2,8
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
  127    CALL TABAYD(8,2,A2,G11,A1,AUX,1)
         GOTO 115
  128    CALL TABAYD(8,2,A2,G22,A1,AUX,1)
         GOTO 115
  129    I4=2
         GOTO 110
  130    I=1
         J=2
         CALL TABAWD(8,2,A2,H12,A1,AUX,1)
  132    I3=8*(I-1)
         J3=8*(J-1)
         DO 155 I1=1,8
            I2=IJT(I1+I3)
            DO 150 J1=1,8
               J2=IJT(J1+J3)
               IF (J2-I2) 140,135,135
  135          K=J2*(J2-1)/2+I2
               GOTO 145
  140          K=I2*(I2-1)/2+J2
  145          IJ2=8*(J1-1)+I1
               AE(K)=AE(K)+A1(IJ2)*T2
  150       CONTINUE
  155    CONTINUE
         I=I+1
         IF(I-2) 157,157,160
  157    I=3
         J=4
         CALL TABAWD(8,2,A2,G12,A1,AUX,1)
         GOTO 132
  160 CONTINUE
C
C CALCUL DU CISAILLEMENT
      IF (LOP-1) 170,170,165
  165 NPPI=10
      NDPI=13
  170 CONTINUE
C
      G11(1,1)=ELAS(4,4)
      G11(2,2)=ELAS(5,5)
      DO 245 L=NPPI,NDPI
         T=DABS(DELTA(L))
         I=3
         DO 175 N=1,36
            A1(N)=PP2S(N,L)*G11(1,1)
  175    CONTINUE
         GOTO 195
  180    DO 185 N=1,36
            A1(N)=PP2S(N,L)*G11(2,2)
  185    CONTINUE
         GOTO 195
  190    T=POIS(L)/T
         CALL AB0D(2,2,8,DFINV(1,1,L),DP2S(1,1,L),A2)
         CALL TABAYD(8,2,A2,G11,A1,AUX,1)
  195    I1=8*(I-1)
         DO 205 I2=1,8
            I3=IJT(I1+I2)
            DO 200 J2=I2,8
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
  215    I1=8*(I-1)
         I4=I-2
         DO 240 I2=1,8
            I3=IJT(I1+I2)
            DO 235 J2=1,8
               J3=IJT(J2+32)
               IF (J3-I3) 220,225,225
  220          K=I3*(I3-1)/2+J3
               GOTO 230
  225          K=J3*(J3-1)/2+I3
  230          AE(K)=AE(K)+T*G11(I4,I4)*VP2S(I2,L)*A2(I4,J2)
  235       CONTINUE
  240    CONTINUE
         I=I+1
         IF (I-4) 215,215,245
  245 CONTINUE
      END
