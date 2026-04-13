      SUBROUTINE ESQ23X(NTYP,NPE,NOTELM,NOTELF,NDSDE,X,Y,SURM,SURF,
     +                  NDSM,VP2S,DP2S,DPQ1,POIS,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU SECOND MEMBRE ELEMENTAIRE D UN L ELEMENT
C ---   QUAQDQ23D OU QUADQ23C (QUAD Q2 3 INCONNUES PLAQUE)
C PARAMETRES D ENTREES :
C ----------------------
C NTYP  : TYPE DE L ELEMENT , 0 : DROIT , 1 : COURBE
C NPE   : NBRE DE POINTS DE L ELEMENT
C NOTELF: OPTION DE TRAITEMENT DE L ELEMENT POUR LES EFFORTS
C NOTELM: OPTION DE TRAITEMENT POUR LE MILIEU
C NDSDE : NO DU SOUS-DOMAINE DE L ELEMENT
C X,Y   : COORDONNEES DES POINTS DE L ELEMENT
C SURF  : TABLEAU DES EFFORTS APPLIQUES
C SURM  : TABLEAU DES DONNEES RELATIVES AU MILIEU
C NDSM  : NBRE DE SECONDS MEMBRES
C VP2S  : VALEURS DES POLYNOMES DE BASE DE Q'2
C         AUX POINTS D INTEGRATION
C DP2S  : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q'2
C         AUX POINTS D INTEGRATION
C DPQ1  : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q1
C         AUX POINTS D INTEGRATION
C POIS  : POIDS DES POINTS D INTEGRATION
C PARAMETRES RESULTATS :
C ----------------------
C BE    : SECOND MEMBRE ELEMENTAIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.TUPINIER LYON1 MAI 84
C ....................................................................
      DIMENSION X(*),Y(*)
      INTEGER IJT(24),NOTELM(*),NOTELF(*)
      DOUBLE PRECISION SURM(*),BE(NDSM,*),DELTA(13),DF(2,2,13),
     +                 DFINV(2,2,13),DP2S(2,8, *),VP2S(8, *),T,
     +                 DPQ1(2,4, *),SURF(NDSM,*),POIS( *),XG(9),YG(9),
     +                 XL,YL,AL,BT,AL2,BT2
      COMMON/THELA0/INV,INDICS,INL,INP,DELTA,DFINV,IJT,NWW(866)
C
C CALCUL DU JACOBIEN DE LA TRANSFORMATION
      LOP1=IABS(NOTELM(1))
      LOP=MOD(LOP1,3)
      IF (INDICS) 5,5,76
    5 CALL AZEROD(2,2,13,DF)
      IF (LOP-1) 15,10,10
   10 NPPI=1
      NDPI=13
      GOTO 20
   15 NPPI=1
      NDPI=9
   20 IF (NTYP) 22,22,45
   22 DO 40 L=NPPI,NDPI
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
   65 DO 70 L=NPPI,NDPI
         DELTA(L)=DF(1,1,L)*DF(2,2,L)-DF(1,2,L)*DF(2,1,L)
         DFINV(1,1,L)=DF(2,2,L)
         DFINV(1,2,L)=-DF(1,2,L)
         DFINV(2,1,L)=-DF(2,1,L)
         DFINV(2,2,L)=DF(1,1,L)
   70 CONTINUE
C PERMUTATION
      DO 75 I=1,8
         I1=3*(I-1)
         IJT(I)=1+I1
         IJT(I+8)=2+I1
         IJT(I+16)=3+I1
   75 CONTINUE
      INDICS=1
C
C SI TRAITEMENT PAR S.P. UTILISATEURS
   76 IF(LOP1.LT.20.AND.NOTELF(1).LT.20) GOTO 105
      IF(NTYP) 78,78,80
   78 AL=0.5D+00*(1.D+00-DSQRT(0.6D+00))
      BT=0.5D+00*(1.D+00+DSQRT(0.6D+00))
      AL2=AL*AL
      BT2=BT*BT
      XG(1)=X(1)*BT2+X(2)*0.1D+00+X(3)*AL2+X(4)*0.1D+00
      YG(1)=Y(1)*BT2+Y(2)*0.1D+00+Y(3)*AL2+Y(4)*0.1D+00
      XG(2)=X(1)*0.1D+00+X(2)*BT2+X(3)*0.1D+00+X(4)*AL2
      YG(2)=Y(1)*0.1D+00+Y(2)*BT2+Y(3)*0.1D+00+Y(4)*AL2
      XG(3)=X(1)*AL2+X(2)*0.1D+00+X(3)*BT2+X(4)*0.1D+00
      YG(3)=Y(1)*AL2+Y(2)*0.1D+00+Y(3)*BT2+Y(4)*0.1D+00
      XG(4)=X(1)*0.1D+00+X(2)*AL2+X(3)*0.1D+00+X(4)*BT2
      YG(4)=Y(1)*0.1D+00+Y(2)*AL2+Y(3)*0.1D+00+Y(4)*BT2
      XG(5)=((X(1)+X(2))*BT+(X(3)+X(4))*AL)/2.D+00
      YG(5)=((Y(1)+Y(2))*BT+(Y(3)+Y(4))*AL)/2.D+00
      XG(6)=((X(1)+X(4))*AL+(X(2)+X(3))*BT)/2.D+00
      YG(6)=((Y(1)+Y(4))*AL+(Y(2)+Y(3))*BT)/2.D+00
      XG(7)=((X(1)+X(2))*AL+(X(3)+X(4))*BT)/2.D+00
      YG(7)=((Y(1)+Y(2))*AL+(Y(3)+Y(4))*BT)/2.D+00
      XG(8)=((X(1)+X(4))*BT+(X(2)+X(3))*AL)/2.D+00
      YG(8)=((Y(1)+Y(4))*BT+(Y(2)+Y(3))*AL)/2.D+00
      XG(9)=(X(1)+X(2)+X(3)+X(4))/4.D+00
      YG(9)=(Y(1)+Y(2)+Y(3)+Y(4))/4.D+00
      GOTO 90
   80 DO 82 I=1,9
         XG(I)=0.D+00
         YG(I)=0.D+00
   82 CONTINUE
      DO 85 I=1,9
         DO 85 J=1,8
            XG(I)=XG(I)+X(J)*VP2S(J,I)/POIS(I)
            YG(I)=YG(I)+Y(J)*VP2S(J,I)/POIS(I)
   85 CONTINUE
   90 IF(NOTELF(1).LT.20) GOTO 100
      Z=0.
      NCOMP=1
      LONG=NDSM
      DO 95 L=1,9
         XL=XG(L)
         YL=YG(L)
         CALL SPEFOO(NDSDE,XL,YL,Z,LONG,NCOMP,SURF(1,L))
   95 CONTINUE
  100 IF(LOP1.LT.20) GOTO 105
      XL=XG(9)
      YL=YG(9)
      Z=0.
      NCOMP=1
      LVAL=3
      IF(NOTELM(1).LE.0) LVAL=7
      CALL SPELAS(NDSDE,XL,YL,Z,LVAL,NCOMP,SURM)
C
C CALCUL DES SECONDS MEMBRES DE SURFACE
  105 H=SURM(3)
      IF(NOTELM(1).LE.0) H=SURM(7)
      CALL AZEROD(1,NDSM,24,BE)
      DO 120 L=1,9
C         L1=L-1    OPTIM
         DO 115 J=1,8
            T=VP2S(J,L)*DELTA(L)*H
            I=IJT(J+16)
            DO 110 N=1,NDSM
               BE(N,I)=BE(N,I)+T*SURF(N,L)
  110       CONTINUE
  115    CONTINUE
  120 CONTINUE
C
      END
