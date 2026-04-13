      SUBROUTINE ECQ13D(NOCAL,LOPT,NMMAST,NTYTA,NINDI,NSTOC,NDSDE,X,Y,
     +                  SUR,LSUR,NSIGMA,SIGMAE,DSIGMA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C ---   DE L ELEMENT QUADQ13D ELASTIQUE
C PARAMETRES D ENTREE :
C ---------------------
C NOCAL  : 1 POUR LE PREMIER PASSAGE , 2 ENSUITE
C LOPT   : OPTION DE TRAITEMENT DE L ELEMENT
C          LOPT>2     ISOTROPE DEFORMATIONS PLANES
C          0<LOPT<=2  ISOTROPE CONTRAINTES PLANES
C          -2<=LOPT<0 ORTHOTROPE
C          LOPT<-2    ANISOTROPE
C          |LOPT|>20 TRAITEMENT PAR SOUS-PROGRAMMES UTILISATEURS
C NMMAST : NBRE DE MOTS DU TABLEAU
C NTYTA  : TYPE DU TABLEAU
C NINDI  : NBRE D INDICES (1)
C NSTOC  : CODE DE STOCKAGE (-1 NON SYMETRIQUE)
C NDSDE  : NO DU SOUS-DOMAINE DE L ELEMENT
C X,Y    : COORDONNEES DES POINTS DE L ELEMENT
C SUR    : MATRICE D ELASTICITE ET EPAISSEUR SI LOPT<0
C          MODULE DE YOUNG , COEFF DE POISSON ET EPAISSEUR SI LOPT>0
C LSUR   : NBRE DE MOTS DU TABLEAU SUR
C PARAMETRES RESULTATS :
C ----------------------
C NSIGMA : TABLEAU DESCRIPTIF DE SIGMAE ET DE DSIGMA . TYPE ENTIER .
C SIGMAE : COORDONNEES DES POINTS DE CALCUL          .      REEL   .
C DSIGMA : LE TABLEAU DES CONTRAINTES                .      D.P.   .
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F.TUPINIER    LYON1   MAI 84
C ......................................................................
      DIMENSION X(*),Y(*),SIGMAE(2)
      INTEGER NSIGMA(10),IJT
      DOUBLE PRECISION SUR(*),DSIGMA(*),ELAS(5,5),DPQ1,VPQ1,
     +                 DELTA(5),DF(2,2,5),DFINV(2,2,5),DEFOF(3,4),
     +                 DEFOC(2,4),ELAF(3,3),G(3,4),A1(3,8),A2(4,8),
     +                 A3(2,4),A4(2,12),T,H,XG,YG
      COMMON/THELA0/INV,INDICS,INL,INP,DELTA,DFINV,NWW(970)
      COMMON/CARACT/VPQ1(4,5),DPQ1(2,4,5),IJT(12)
      DATA DEFOF/1.D+00,4*0.D+00,1.D+00,2*0.D+00,1.D+00,0.D+00,1.D+00,
     +           0.D+00/
      DATA DEFOC/1.D+00,2*0.D+00,2*1.D+00,2*0.D+00,1.D+00/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 12 + 60*NBREMO
      NSTOC=-1
      IF (NOCAL-1) 1,1,15
    1 NINDI=1
      LSUR = 7*NBREMO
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
         I1=3*(I-1)
         IJT(I)=1+I1
         IJT(I+4)=2+I1
         IJT(I+8)=3+I1
   12 CONTINUE
      RETURN
C
C CALCUL DU JACOBIEN DE LA TRANSFORMATION
   15 IF (INDICS) 20,20,70
   20 CALL AZEROD(2,2,5,DF)
      DO 40 L=1,5
         DO 35 I=1,2
            DO 30 N=1,4
               DF(I,1,L)=DF(I,1,L)+DPQ1(I,N,L)*X(N)
               DF(I,2,L)=DF(I,2,L)+DPQ1(I,N,L)*Y(N)
   30       CONTINUE
   35    CONTINUE
   40 CONTINUE
      DO 60 L=1,5
         DELTA(L)=DF(1,1,L)*DF(2,2,L)-DF(1,2,L)*DF(2,1,L)
         DFINV(1,1,L)=DF(2,2,L)
         DFINV(1,2,L)=-DF(1,2,L)
         DFINV(2,1,L)=-DF(2,1,L)
         DFINV(2,2,L)=DF(1,1,L)
   60 CONTINUE
      INDICS=1
C
C INITIALISATION DU 1ER TABLEAU
   70 NSIGMA(1)=1
      NSIGMA(2)=10
      NSIGMA(3)=12
      NSIGMA(4)=2
      NSIGMA(5)=2
      NSIGMA(6)=1
      NSIGMA(7)=NTYTA
      NSIGMA(8)=5
      NSIGMA(9)=12
      NSIGMA(10)=0
C
C CALCUL DES COORDONNEES DU BARYCENTRE
      SIGMAE(1)=(X(1)+X(2)+X(3)+X(4))/4.0
      SIGMAE(2)=(Y(1)+Y(2)+Y(3)+Y(4))/4.0
C
      LOP1=IABS(LOPT)
      IF (LOP1.LT.20) GOTO 75
      XG=SIGMAE(1)
      YG=SIGMAE(2)
      Z=0.
      NCOMP=1
      LVAL=3
      IF (LOPT.LT.0) LVAL=7
      CALL SPELAS(NDSDE,XG,YG,Z,LVAL,NCOMP,SUR)
C
C CALCUL DES CONTRAINTES
   75 CALL ELAQ1H(SUR,LOPT,ELAS,H)
      DO 85 I=1,3
         DO 80 J=1,3
            ELAF(I,J)=ELAS(I,J)
   80    CONTINUE
   85 CONTINUE
      CALL AZEROD(1,1,66,DSIGMA)
      CALL AB0D(3,3,4,ELAF,DEFOF,G)
      CALL AB0D(2,2,4,DFINV(1,1,5),DPQ1(1,1,5),A3)
      CALL AZEROD(1,4,8,A2)
      T=DABS(DELTA(5))
      DO 95 I=1,2
         DO 90 J=1,4
            A3(I,J)=A3(I,J)/T
   90    CONTINUE
   95 CONTINUE
      DO 105 J=1,4
         J1=J+4
         DO 100 I=1,2
            I1=I+2
            A2(I,J)=A3(I,J)
            A2(I1,J1)=A3(I,J)
  100    CONTINUE
  105 CONTINUE
      CALL AB0D(3,4,8,G,A2,A1)
      DO 110 I=1,8
         I1=5*(IJT(I)-1)+1
         DSIGMA(I1)=A1(1,I)
         DSIGMA(I1+1)=A1(2,I)
         DSIGMA(I1+2)=A1(3,I)
  110 CONTINUE
      CALL AZEROD(1,2,12,A4)
      DO 120 J=1,4
         J1=J+4
         J2=J+8
         A4(1,J)=VPQ1(J,5)
         A4(2,J1)=A4(1,J)
         DO 115 I=1,2
            A4(I,J2)=A3(I,J)
  115    CONTINUE
  120 CONTINUE
      DO 125 I=1,12
         I1=5*IJT(I)-1
         DSIGMA(I1)=A4(1,I)*ELAS(4,4)
         DSIGMA(I1+1)=A4(2,I)*ELAS(5,5)
  125 CONTINUE
      END
