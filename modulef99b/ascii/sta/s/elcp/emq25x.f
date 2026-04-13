      SUBROUTINE EMQ25X(NTYP,NPE,LOPT,NDSDE,X,Y,SUR,PP2S,DP2S,DPQ1,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE MASSE DE L' ELEMENT QUADQ25D OU
C ---   QUADQ25C (QUAD Q2 5 INCONNUES PLAQUE)
C PARAMETRES D ENTREE :
C ---------------------
C NTYP  : TYPE DE L ELEMENT , 0 : DROIT , 1 : COURBE
C NPE   : NBRE DE POINTS DE L ELEMENT
C LOPT  : OPTION DE TRAITEMENT DE LA MASSE
C NDSDE : NO DU SOUS-DOMAINE DE L ELEMENT
C X,Y   : COORDONNEES DES POINTS DE L ELEMENT
C SUR   : MASSE VOLUMIQUE ET EPAISSEUR
C PP2S  : VALEURS DES PRODUITS DES POLYNOMES DE BASE DE Q'2
C         AUX POINTS D INTEGRATION
C DPQ1  : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q1
C         AUX POINTS D INTEGRATION
C DP2S  : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q'2
C         AUX POINTS D INTEGRATION
C PARAMETRES RESULTATS :
C ----------------------
C AE    : MATRICE ELEMENTAIRE DE MASSE STOCKEE SOUS FORME SYMETRIQUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.TUPINIER LYON1 MAI 84
C ....................................................................
      DIMENSION X(*),Y(*)
      INTEGER IJT(40)
      DOUBLE PRECISION AE(*),SUR(*),R1,R3,DELTA(13),DF(2,2,13),
     +                 DFINV(2,2,13),PP2S(36, *),DP2S(2,8, *),
     +                 DPQ1(2,4, *),T1,T3,XG,YG
      COMMON/THELA0/INV,INDICS,INL,INP,DELTA,DFINV,IJT,NWW(850)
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
C
   15 IF (INDICS) 20,20,48
   20 CALL AZEROD(2,2,13,DF)
      IF (NTYP) 25,25,35
   25 DO 32 L=NPPI,NDPI
         DO 30 I=1,2
            DO 27 N=1,NPE
               DF(I,1,L)=DF(I,1,L)+DPQ1(I,N,L)*X(N)
               DF(I,2,L)=DF(I,2,L)+DPQ1(I,N,L)*Y(N)
   27       CONTINUE
   30    CONTINUE
   32 CONTINUE
      GOTO 42
   35 DO 40 L=NPPI,NDPI
         DO 38 I=1,2
            DO 36 N=1,NPE
               DF(I,1,L)=DF(I,1,L)+DP2S(I,N,L)*X(N)
               DF(I,2,L)=DF(I,2,L)+DP2S(I,N,L)*Y(N)
   36       CONTINUE
   38    CONTINUE
   40 CONTINUE
   42 DO 44 L=NPPI,NDPI
         DELTA(L)=DF(1,1,L)*DF(2,2,L)-DF(1,2,L)*DF(2,1,L)
         DFINV(1,1,L)=DF(2,2,L)
         DFINV(1,2,L)=-DF(1,2,L)
         DFINV(2,1,L)=-DF(2,1,L)
         DFINV(2,2,L)=DF(1,1,L)
   44 CONTINUE
C PERMUTATION
      DO 46 I=1,8
         I1=5*(I-1)
         IJT(I)=1+I1
         IJT(I+8)=2+I1
         IJT(I+16)=3+I1
         IJT(I+24)=4+I1
         IJT(I+32)=5+I1
   46 CONTINUE
      INDICS=1
C
C SI TRAITEMENT PAR SOUS-PROGRAMMES UTILISATEURS
   48 IF(LOP1.LT.20) GOTO 65
      IF(NTYP) 50,50,55
   50 XG=DBLE(X(1)+X(2)+X(3)+X(4))/4.D+00
      YG=DBLE(Y(1)+Y(2)+Y(3)+Y(4))/4.D+00
      GOTO 60
   55 XG=-DBLE(X(1)+X(2)+X(3)+X(4))/4.D+00
     +    +DBLE(X(5)+X(6)+X(7)+X(8))/2.D+00
      YG=-DBLE(Y(1)+Y(2)+Y(3)+Y(4))/4.D+00
     +    +DBLE(Y(5)+Y(6)+Y(7)+Y(8))/2.D+00
   60 NCOMP=1
      LVAL=2
      Z=0.
      CALL SPROTC(NDSDE,XG,YG,Z,NCOMP,LVAL,SUR)
C CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE
C
   65 CALL AZEROD(1,1,820,AE)
      R1=SUR(1)*SUR(2)
      R3=SUR(1)*(SUR(2)**3)/12.D+00
      DO 150 I=1,8
         I1=IJT(I)
         I2=IJT(I+8)
         I3=IJT(I+16)
C         I4=IJT(I+24)      OPTIM
         I5=IJT(I+32)
         DO 140 J=I,8
            J1=IJT(J)
            J2=IJT(J+8)
            J3=IJT(J+16)
C            J4=IJT(J+24)   OPTIM
            J5=IJT(J+32)
            K1=J1*(J1-1)/2+I1
            K2=J2*(J2-1)/2+I2
            K3=J3*(J3-1)/2+I3
C            K4=J4*(J4-1)/2+I4
            K5=J5*(J5-1)/2+I5
            K=J*(J-1)/2+I
            T3=0.D+00
            IF (LOP-1) 80,75,70
   70       NDPI=9
            GOTO 80
   75       NPPI=10
   80       DO 85 L=NPPI,NDPI
               T3=T3+PP2S(K,L)*DABS(DELTA(L))
   85       CONTINUE
            IF (LOP-1) 90,90,95
   90       T1=T3
            GOTO 110
   95       T1=0.D+00
            DO 100 L=10,13
               T1=T1+PP2S(K,L)*DABS(DELTA(L))
  100       CONTINUE
  110       AE(K1)=R1*T3
            AE(K2)=AE(K1)
            AE(K3)=R3*T3
            AE(K5)=R1*T1
  140    CONTINUE
  150 CONTINUE
      END
