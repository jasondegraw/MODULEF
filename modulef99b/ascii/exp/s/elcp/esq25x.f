      SUBROUTINE ESQ25X(NTYP,NPE,NOTELM,NOTELF,NDSDE,X,Y,SURM,SURF,
     +                  NOPTIO,TETA,NDSM,VP2S,DP2S,POIS,DPQ1,BE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DU SECOND MEMBRE ELEMENTAIRE D UN L ELEMENT
C ---   QUAQDQ25D OU QUADQ25C (QUAD Q2 5 INCONNUES PLAQUE)
C PARAMETRES D ENTREES :
C ----------------------
C NTYP  : TYPE DE L ELEMENT , 0 : DROIT , 1 : COURBE
C NPE   : NBRE DE POINTS DE L ELEMENT
C NOTELM: OPTION DE TRAITEMENT DE L ELEMENT POUR LE MILIEU
C NOTELF: OPTION DE TRAITEMENT POUR LES EFFORTS
C NDSDE : NO DU SOUS-DOMAINE DE L ELEMENT
C X,Y   : COORDONNEES DES POINTS DE L ELEMENT
C SURF  : TABLEAU DES EFFORTS APPLIQUES
C SURM  : DONNEES POUR LE MILIEU
C NOPTIO: OPTION DE TRATEMENT (ELASTIQUE OU THERMOELASTIQUE)
C TETA  : TEMPERATURE
C NDSM  : NBRE DE SECONDS MEMBRES
C VP2S  : VALEURS DES POLYNOMES DE BASE DE Q'2
C         AUX POINTS D INTEGRATION
C DP2S  : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q'2
C         AUX POINTS D INTEGRATION
C POIS  : POIDS DES POINTS D INTEGRATION
C DPQ1  : VALEURS DES DERIVEES DES POLYNOMES DE BASE DE Q1
C         AUX POINTS D INTEGRATION
C PARAMETRES RESULTATS :
C ----------------------
C BE    : SECOND MEMBRE ELEMENTAIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.TUPINIER LYON MAI 84
C ....................................................................
      DIMENSION X(*),Y(*)
      INTEGER IJT(40),NOTELM(*),NOTELF(*)
      DOUBLE PRECISION SURM(*),BE(NDSM,*),DELTA(13),DF(2,2,13),
     +                 DFINV(2,2,13),DP2S(2,8, *),VP2S(8, *),T,A1(2,8),
     +                 DPQ1(2,4, *),POIS( *),SURF(NDSM,4,*),EPSI,H,XL,
     +                 TETA(NDSM,*),XG(9),YG(9),YL,BETA1,AL,BT,AL2,BT2,
     +                 BETA2
      COMMON/THELA0/INV,INDICS,INL,INP,DELTA,DFINV,IJT,NWW(850)
C
C CALCUL DU JACOBIEN DE LA TRANSFORMATION
      LOP1=IABS(NOTELM(1))
      LOP=MOD(LOP1,3)
      IF (INDICS) 5,5,80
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
         I1=5*(I-1)
         IJT(I)=1+I1
         IJT(I+8)=2+I1
         IJT(I+16)=3+I1
         IJT(I+24)=4+I1
         IJT(I+32)=5+I1
   75 CONTINUE
      INDICS=1
C
C SI TRAITEMENT PAR S.P. UTILISATEURS
   80 LOP2=MOD(NOTELF(1),2)
      IF(LOP1.LT.20.AND.NOTELF(1).LT.20) GOTO 105
      IF (NTYP) 82,82,85
   82 AL=0.5D+00*(1.D+00-DSQRT(0.6D+00))
      BT=0.5D+00*(1.D+00+DSQRT(0.6D+00))
      AL2=AL*AL
      BT2=BT*BT
      XG(1)=X(1)*BT2+X(2)*0.1D0+X(3)*AL2+X(4)*0.1D0
      YG(1)=Y(1)*BT2+Y(2)*0.1D0+Y(3)*AL2+Y(4)*0.1D0
      XG(2)=X(1)*0.1D0+X(2)*BT2+X(3)*0.1D0+X(4)*AL2
      YG(2)=Y(1)*0.1D0+Y(2)*BT2+Y(3)*0.1D0+Y(4)*AL2
      XG(3)=X(1)*AL2+X(2)*0.1D0+X(3)*BT2+X(4)*0.1D0
      YG(3)=Y(1)*AL2+Y(2)*0.1D0+Y(3)*BT2+Y(4)*0.1D0
      XG(4)=X(1)*0.1D0+X(2)*AL2+X(3)*0.1D0+X(4)*BT2
      YG(4)=Y(1)*0.1D0+Y(2)*AL2+Y(3)*0.1D0+Y(4)*BT2
      XG(5)=((X(1)+X(2))*BT+(X(3)+X(4))*AL)/2.D0
      YG(5)=((Y(1)+Y(2))*BT+(Y(3)+Y(4))*AL)/2.D0
      XG(6)=((X(1)+X(4))*AL+(X(2)+X(3))*BT)/2.D0
      YG(6)=((Y(1)+Y(4))*AL+(Y(2)+Y(3))*BT)/2.D0
      XG(7)=((X(1)+X(2))*AL+(X(3)+X(4))*BT)/2.D0
      YG(7)=((Y(1)+Y(2))*AL+(Y(3)+Y(4))*BT)/2.D0
      XG(8)=((X(1)+X(4))*BT+(X(2)+X(3))*AL)/2.D0
      YG(8)=((Y(1)+Y(4))*BT+(Y(2)+Y(3))*AL)/2.D0
      XG(9)=(X(1)+X(2)+X(3)+X(4))/4.D0
      YG(9)=(Y(1)+Y(2)+Y(3)+Y(4))/4.D0
      GOTO 90
   85 DO 86 I=1,9
         XG(I)=0.D0
         YG(I)=0.D0
   86 CONTINUE
      DO 88 I=1,9
         DO 88 J=1,8
            XG(I)=XG(I)+X(J)*VP2S(J,I)/POIS(I)
            XG(I)=XG(I)+X(J)*VP2S(J,I)/POIS(I)
   88 CONTINUE
   90 IF(NOTELF(1).LT.20) GOTO 100
      Z=0.
      NCOMP=4
      LONG=NDSM*NCOMP
      DO 95 L=1,9
         XL=XG(L)
         YL=YG(L)
         CALL SPEFOO(NDSDE,XL,YL,Z,LONG,NCOMP,SURF(1,1,L))
   95 CONTINUE
  100 IF(LOP1.LT.20)  GOTO 105
      XL=XG(9)
      YL=YG(9)
      Z=0.
      NCOMP=1
      LVAL=3
      IF(NOTELM(1).LT.0) LVAL=7
      CALL SPELAS(NDSDE,XL,YL,Z,LVAL,NCOMP,SURM)
C
C CALCUL DES SECONDS MEMBRES DE SURFACE
  105 H=SURM(3)
      IF(NOTELM(1).LT.0) H=SURM(7)
      CALL AZEROD(1,NDSM,40,BE)
      DO 120 L=1,9
C         L1=L-1
         DO 115 J=1,8
            T=VP2S(J,L)*DELTA(L)*H
            I1=IJT(J)
            I2=IJT(J+8)
            I3=IJT(J+32)
            DO 110 N=1,NDSM
               BE(N,I1)=BE(N,I1)+T*SURF(N,1,L)
               BE(N,I2)=BE(N,I2)+T*SURF(N,2,L)
               BE(N,I3)=BE(N,I3)+T*SURF(N,3,L)
  110       CONTINUE
  115    CONTINUE
  120 CONTINUE
C
C CALCUL DES CONTRIBUTIONS THERMIQUES
C
      IF(LOP2.NE.0) RETURN
      BETA1=SURM(4)
      IF(NOTELM(1).LT.0) BETA1=SURM(8)
      IF(LOP1.LT.20) GOTO 125
      LVAL=1
      CALL SPDILA(NDSDE,XL,YL,Z,LVAL,LVAL,BETA1)
  125 BETA2=BETA1
      IF (NOTELM(1).NE.(-4).AND.NOTELM(1).NE.(-5).AND.NOTELM(1).NE.(-6))
     +    GOTO 128
      BETA1=SURM(12)
      BETA2=SURM(13)
  128 DO 150 L=1,9
         CALL AB0D(2,2,8,DFINV(1,1,L),DPQ1(1,1,L),A1)
         EPSI=DABS(DELTA(L))*POIS(L)*H/DELTA(L)
         DO 150 J=1,8
            I1=IJT(J)
            I2=IJT(J+8)
            DO 150 N=1,NDSM
               IF(NOPTIO) 130,130,135
  130          T=SURF(N,4,L)
               GOTO 145
  135          T=0.D0
               DO 140 I=1,8
                  T=T+TETA(N,I)*VP2S(I,L)/POIS(L)
  140          CONTINUE
  145          BE(N,I1)=BE(N,I1)+BETA1*EPSI*T*A1(1,J)
               BE(N,I2)=BE(N,I2)+BETA2*EPSI*T*A1(2,J)
  150 CONTINUE
      END
