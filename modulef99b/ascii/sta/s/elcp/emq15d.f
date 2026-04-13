      SUBROUTINE EMQ15D(NOCAL,LOPT,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,X,Y,
     +                  SUR,LSUR,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE DE MASSE DE L ELEMENT QUADQ15D ELASTIQUE
C ---   (QUAD Q1 5 INCONNUES)
C PARAMETRES D ENTREE :
C ---------------------
C NOCAL  : 1 POUR LE PREMIER PASSAGE , 2 ENSUITE
C LOPT   : OPTION DE TRAITEMENT DE LA MASSE
C             LOPT>2      ISOTROPE DEFORMATIONS PLANES
C             0<LOPT<3    ISOTROPE CONTRAINTES PLANES
C             -2<=LOPT<0  ORTHOTROPE
C             LOPT<-2     ANISOTROPE
C                LOPT MULTIPLE DE 2         INTEGRATION EXACTE
C                LOPT MULTIPLE DE 2 PLUS 1  INTEGRATION REDUITE
C                |LOPT|>20 TRAITEMENT S.P. UTILISATEURS
C NMMAST : NBRE DE MOTS DE LA MATRICE
C NTYTA  : TYPE DE LA MATRICE (5:DOUBLE PRECISION)
C NINDI  : NBRE D INDICES (1)
C NSTOC  : CODE DE STOCKAGE (1 SYMETRIQUE)
C NDSDE  : NO DU SOUS-DOMAINE DE L ELEMENT
C X,Y    : COORDONNEES DES POINTS DE L ELEMENT
C SUR    : DENSITE VOLUMIQUE ET EPAISSEUR
C LSUR   : NBRE DE MOTS DU TABLEAU SUR
C PARAMETRES RESULTATS :
C ----------------------
C AE     : MATRICE DE MASSE DE L ELEMENT. SEULE LA PARTIE SUPERIEURE
C          DE HAUT EN BAS ET DE GAUCHE A DROITE EST STOCKEE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F.TUPINIER    LYON1  MAI 84
C ....................................................................
      DIMENSION X(*),Y(*)
      DOUBLE PRECISION AE(*),SUR(*),R1,R3,DELTA(5),DF(2,2,5),XG,YG,
     +                 DFINV(2,2,5),VPQ1,DPQ1,T1,T3,AL,BT
      INTEGER IJT
      COMMON/THELA0/INV,INDICS,INL,INP,DELTA,DFINV,NWW(970)
      COMMON/CARQ15/VPQ1(4,5),DPQ1(2,4,5),IJT(20)
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NSTOC=1
      NMMAST=210*NBREMO
      IF (NOCAL-1) 1,1,15
    1 NINDI=1
      LSUR=2*NBREMO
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
   15 CONTINUE
C
C CALCUL DU JACOBIEN DE LA TRANSFORMATION
C
      LOP1=IABS(LOPT)
      LOP=MOD(LOP1,2)
C
      IF (INDICS) 20,20,45
   20 CALL AZEROD(2,2,5,DF)
      DO 35 L=1,5
         DO 30 I=1,2
            DO 25 N=1,4
               DF(I,1,L)=DF(I,1,L)+DPQ1(I,N,L)*X(N)
               DF(I,2,L)=DF(I,2,L)+DPQ1(I,N,L)*Y(N)
   25       CONTINUE
   30    CONTINUE
   35 CONTINUE
      DO 40 L=1,5
         DELTA(L)=DF(1,1,L)*DF(2,2,L)-DF(1,2,L)*DF(2,1,L)
         DFINV(1,1,L)=DF(2,2,L)
         DFINV(1,2,L)=-DF(1,2,L)
         DFINV(2,1,L)=-DF(2,1,L)
         DFINV(2,2,L)=DF(1,1,L)
   40 CONTINUE
      INDICS=1
C
C SI TRAITEMENT PAR SOUS-PROGRAMMES UTILISATEURS
   45 IF(LOP1.LT.20) GOTO 50
      XG=DBLE(X(1)+X(2)+X(3)+X(4))/4.D+00
      YG=DBLE(Y(1)+Y(2)+Y(3)+Y(4))/4.D+00
      NCOMP=1
      LVAL=2
      Z=0.
      CALL SPROTC(NDSDE,XG,YG,Z,LVAL,NCOMP,SUR)
C
C CALCUL DE LA MATRICE ELEMENTAIRE DE MASSE
C
   50 CALL AZEROD(1,1,210,AE)
      R1=SUR(1)*SUR(2)
      R3=SUR(1)*(SUR(2)**3)/12.D+00
      DO 100 I=1,4
         I1=IJT(I)
         I2=IJT(I+4)
         I3=IJT(I+8)
         I4=IJT(I+12)
         I5=IJT(I+16)
         DO 95 J=I,4
            J1=IJT(J)
            J2=IJT(J+4)
            J3=IJT(J+8)
            J4=IJT(J+12)
            J5=IJT(J+16)
            K1=J1*(J1-1)/2+I1
            K2=J2*(J2-1)/2+I2
            K3=J3*(J3-1)/2+I3
            K4=J4*(J4-1)/2+I4
            K5=J5*(J5-1)/2+I5
            T3=0.D+00
            DO 60 L=1,4
               T3=T3+VPQ1(I,L)*VPQ1(J,L)*DABS(DELTA(L))/4.D+00
   60       CONTINUE
            IF (LOP-1) 65,70,70
   65       T1=T3
            GOTO 80
   70       T1=VPQ1(I,5)*VPQ1(J,5)*DABS(DELTA(5))
   80       AE(K1)=R1*T3
            AE(K2)=AE(K1)
            AE(K3)=R3*T3
            AE(K4)=AE(K3)
            AE(K5)=R1*T1
   95    CONTINUE
  100 CONTINUE
      END
