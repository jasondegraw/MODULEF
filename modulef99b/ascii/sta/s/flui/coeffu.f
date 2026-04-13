      SUBROUTINE COEFFU(J21,X,Y,Z,JBU,ADIU,LBAU,FDU,AJAI,VAR,
     +                  ITRI,IQUA,FFU,FFORC)
C ----------------------------------------------------------------------
C PROGRAMMEUR : CONCA
C               D. STEER  -  INRIA
C               C. BOURGOIN  -  STAGE  SNCF
C ----------------------------------------------------------------------
C
C     CALCUL DES COEFFICIENTS ASSOCIES AUX MATRICES DE LA VITESSE
C
C     FFU  VECTEUR AUXILIAIRE DE CALCUL
C
C     EN ENTREE  :
C              Z   CONTIENT LES CONDITIONS LIMITES
C
C     EN SORTIE  :
C              ADIU  CONTIENT LA MATRICE DE RESOLUTION VITESSE
C               2 ALPHA  INT( U . V )  +  2/3 NU  INT( GRAD U . GRAD V )
C              Z     CONTIENT LA PARTIE DE SECOND MEMBRE DU
C                    A LA CONDITION LIMITE
C              FDU   CONTIENT LA PARTIE DE SECOND MEMBRE DU
C                    A LA FORCE EXTERIEURE
C
C             FFORC : SUBROUTINE DESCRIPTIVE DES EFFORTS
C
C ----------------------------------------------------------------------
      EXTERNAL FFORC
      DOUBLE PRECISION GRAD(8,2),ADIU(*),FDU(*),AJAI(2,2,*),
     +VAR(2,*), CI1,CI2,COIP,CI,CJ,CK,COE0,COE1,COE2,DETA,
     +AUX,ALPHA,ANU,SUR2,CONF1,CONF2,FF1(9),FF2(9),
     +C,DELTA(9),DF11(9),DF12(9),DF22(9),DF21(9),DEL(9),
     +DSCHA,SCHA,DRCHA,POIDS,RCHA,C10,C60,C15,C815,C415,
     +DZ1X,DZ1Y,DZ2X,DZ2Y,F1,F2,Z1,Z2,AK2,AK3,EPS,Z(*),FFU(*)
      DIMENSION J21(*),JBU(*),LBAU(*),ITRI(6,*),IQUA(8,*),X(*),Y(*)
      COMMON/NSC106/ CI1(3,6),CI2(3,6),COIP,CI(6),CJ(6),CK(3)
      COMMON/NSC112/ LL(6,6)
      COMMON/NSC111/RCHA(4,9),DRCHA(2,4,9),SCHA(8,9),DSCHA(2,8,9),
     +POIDS(9),C(6,21)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      COMMON/NSC004/NBTRID,NBTRIC,NBQUAD,NBQUAC,NBTRIR,NBQUAR
      COMMON/NSC001/ANU,AK2,AK3,ALPHA,EPS,NTMA,NCOI,NIGR
C
C     INITIALISATIONS
      C10=1.D0/(60.D0*ALPHA)
      C60=1.D0/(360.D0*ALPHA)
      C15=1.D0/(90.D0*ALPHA)
      C415=4.D0/(90.D0*ALPHA)
      C815=2*C415
C
      LIMS=LBAU(NSIU+1)
      DO 10 I=1,LIMS
      ADIU(I)=0.
   10 CONTINUE
      DO 20 I=1,NSTU2
      FDU(I)=0.
      FFU(I)=0.
   20 CONTINUE
C
C
C     ELEMENTS TRIANGULAIRES DROITS
C
C
C     TERME : (2/3)*NU*(D(.),D(.)) + 2*ALPHA*(.,.)    ET   (F,.)
C
      COE0=(2./3.)*ANU
      NT2=0
      IF (NBTRID.EQ.0) GO TO 100
      NT1=NT2+1
      NT2=NT2+NBTRID
      DO 83 NT=NT1,NT2
      SUR2=VAR(2,NT)
      DETA=VAR(1,NT)
C
C MATRICES
C
      DO 70 K=1,3
C
C GRADIENT DES FONCTIONS DE BASE ET DE LA CONDITION INITIALE
C
      DZ1X=0.
      DZ1Y=0.
      DZ2X=0.
      DZ2Y=0.
      DO 40 J=1,6
      GRAD(J,1)=AJAI(1,1,NT)*CI1(K,J)+AJAI(1,2,NT)*CI2(K,J)
      GRAD(J,2)=AJAI(2,1,NT)*CI1(K,J)+AJAI(2,2,NT)*CI2(K,J)
      NJ2=ITRI(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      Z1=Z(NJ1)
      Z2=Z(NJ2)
      DZ1X=DZ1X+Z1*GRAD(J,1)
      DZ2X=DZ2X+Z2*GRAD(J,1)
      DZ1Y=DZ1Y+Z1*GRAD(J,2)
      DZ2Y=DZ2Y+Z2*GRAD(J,2)
   40 CONTINUE
C
C TERME : (2/3 *ANU*(G(.),G(.)) ET (2./3)*ANU*(G(Z),G(.))
C
      COE1=COE0*DETA
      DO 60 J=1,6
      NJ0=ITRI(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 60
      FDU(NJ1)=FDU(NJ1)-COE1*(DZ1X*GRAD(J,1)+DZ1Y*GRAD(J,2))
      FDU(NJ2)=FDU(NJ2)-COE1*(DZ2X*GRAD(J,1)+DZ2Y*GRAD(J,2))
      JA=LBAU(NJ0+1)-NJ0
      DO 50 I=1,6
      NI0=ITRI(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 50
      IF(NI0.GT.NJ0) GO TO 50
      JA1=JA+NI0
      ADIU(JA1)=ADIU(JA1)+COE1*(GRAD(J,1)*GRAD(I,1)+GRAD(J,2)*GRAD(I,2))
   50 CONTINUE
   60 CONTINUE
C
   70 CONTINUE
C
C TERME :2*ALPHA*(.,.)ET 2*ALPHA*(Z,.)
C
      COE1=ALPHA*SUR2*0.225
      Z1=0.
      Z2=0.
      DO 75 J=1,6
      NJ2=ITRI(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      Z1=Z1+Z(NJ1)*CJ(J)
      Z2=Z2+Z(NJ2)*CJ(J)
   75 CONTINUE
      Z1=Z1*COE1
      Z2=Z2*COE1
      DO 80 J=1,6
      NJ0=ITRI(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 80
      AUX=CI(J)*SUR2
      FDU(NJ1)=FDU(NJ1)-AUX*Z(NJ1)-Z1*CJ(J)
      FDU(NJ2)=FDU(NJ2)-AUX*Z(NJ2)-Z2*CJ(J)
      COE2=COE1*CJ(J)
      JA=LBAU(NJ0+1)-NJ0
      DO 77 I=1,6
      NI0=ITRI(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 77
      IF(NI0.GT.NJ0) GO TO 77
      JA1=JA+NI0
      ADIU(JA1)=ADIU(JA1)+COE2*CJ(I)
   77 CONTINUE
      JA=JA+NJ0
      ADIU(JA)=ADIU(JA)+SUR2*CI(J)
   80 CONTINUE
C
C
C TERME : (F,.)
C
      AUX=VAR(2,NT)/18.D00
C
C   CONTRIBUTION DE LA FORCE EXTERIEURE
C
      CONF1=0.
      CONF2=0.
      DO 30 J=1,3
      NJ=ITRI(J,NT)
      NJ=J21(NJ)
      CALL FFORC(F1,F2,X(NJ),Y(NJ))
      CONF1=CONF1+F1
      CONF2=CONF2+F2
   30 CONTINUE
      CONF1=CONF1*AUX
      CONF2=CONF2*AUX
      DO 90 J=4,6
      NJ2=ITRI(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      FFU(NJ1)=FFU(NJ1)+CONF1
      FFU(NJ2)=FFU(NJ2)+CONF2
   90 CONTINUE
   83 CONTINUE
C
C  FIN DE L INTEGRATION SUR OMEGA
C
C
C     ELEMENTS TRIANGULAIRES COURBES
C
C
C
  100 IF (NBTRIC.EQ.0) GO TO 200
      NT1=NT2+1
      NT2=NT2+NBTRIC
      DO 183 NT=NT1,NT2
      NJ1=ITRI(1,NT)
      NJ2=ITRI(2,NT)
      NJ3=ITRI(3,NT)
      NJ4=ITRI(4,NT)
      NJ5=ITRI(5,NT)
      NJ6=ITRI(6,NT)
      NJ1=J21(NJ1)
      NJ2=J21(NJ2)
      NJ3=J21(NJ3)
      NJ4=J21(NJ4)
      NJ5=J21(NJ5)
      NJ6=J21(NJ6)
C
      X21  = (X(NJ2))-(X(NJ1))
      X31  = (X(NJ3))-(X(NJ1))
      X41  = (X(NJ4))-(X(NJ1))
      X42  = (X(NJ4))-(X(NJ2))
      X54  = (X(NJ5))-(X(NJ4))
      X61  = (X(NJ6))-(X(NJ1))
      X63  = (X(NJ6))-(X(NJ3))
      X65  = (X(NJ6))-(X(NJ5))
C
C
      Y21  = (Y(NJ2))-(Y(NJ1))
      Y31  = (Y(NJ3))-(Y(NJ1))
      Y41  = (Y(NJ4))-(Y(NJ1))
      Y42  = (Y(NJ4))-(Y(NJ2))
      Y54  = (Y(NJ5))-(Y(NJ4))
      Y61  = (Y(NJ6))-(Y(NJ1))
      Y63  = (Y(NJ6))-(Y(NJ3))
      Y65  = (Y(NJ6))-(Y(NJ5))
C
      DF11(1) = 2.00*Y54+Y61+Y63
      DF11(2) = 2.00*Y54-Y61-Y63
      DF11(3) = Y31
C
      DF12(1) = -Y21
      DF12(2) =  2.00*Y65+Y41+Y42
      DF12(3) = (2.00*Y65-Y41-Y42)
C
      DF21(1) = -(2.00*X54+X61+X63)
      DF21(2) = -(2.00*X54-X61-X63)
      DF21(3) = -X31
C
      DF22(1) = X21
      DF22(2) = -(2.00*X65+X41+X42)
      DF22(3) = -(2.00*X65-X41-X42)
C
      DO 155 K=1,3
         DELTA(K)=DF11(K)*DF22(K)-DF12(K)*DF21(K)
         DELTA(K+3)=DELTA(K)
  155 CONTINUE
      DELTA(1)=(3.00*X41+X42)*(Y63+3.00*Y61)-(X63+3.00*X61)*
     +         (3.00*Y41+Y42)
      DELTA(2)=-(X41+3.00*X42)*(4.00*Y54-Y31)+(4.00*X54-X31)*
     +            (Y41+3.00*Y42)
      DELTA(3)=(X21+4.00*X65)*(3.00*Y63+Y61)-(3.00*X63+X61)*
     +          (Y21+4.00*Y65)
C
C MATRICES
C
      DO 170 K=1,3
C
C GRADIENT DES FONCTIONS DE BASE ET DE LA CONDITION LIMITE
C
      DZ1X=0.
      DZ1Y=0.
      DZ2X=0.
      DZ2Y=0.
      DO 140 J=1,6
      GRAD(J,1)=DF11(K)*CI1(K,J)+DF12(K)*CI2(K,J)
      GRAD(J,2)=DF21(K)*CI1(K,J)+DF22(K)*CI2(K,J)
      NJ2=ITRI(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      Z1=Z(NJ1)
      Z2=Z(NJ2)
      DZ1X=DZ1X+Z1*GRAD(J,1)
      DZ2X=DZ2X+Z2*GRAD(J,1)
      DZ1Y=DZ1Y+Z1*GRAD(J,2)
      DZ2Y=DZ2Y+Z2*GRAD(J,2)
  140 CONTINUE
C
C TERME : (2/3 *ANU*(G(.),G(.)) ET (2./3)*ANU*(G(Z),G(.))
C
      COE1=COE0/(DELTA(K+3)*6.00)
      DO 160 J=1,6
      NJ0=ITRI(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 160
      FDU(NJ1)=FDU(NJ1)-COE1*(DZ1X*GRAD(J,1)+DZ1Y*GRAD(J,2))
      FDU(NJ2)=FDU(NJ2)-COE1*(DZ2X*GRAD(J,1)+DZ2Y*GRAD(J,2))
      JA=LBAU(NJ0+1)-NJ0
      DO 150 I=1,6
      NI0=ITRI(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 150
      IF(NI0.GT.NJ0) GO TO 150
      JA1=JA+NI0
      ADIU(JA1)=ADIU(JA1)+COE1*(GRAD(J,1)*GRAD(I,1)+GRAD(J,2)*GRAD(I,2))
  150 CONTINUE
  160 CONTINUE
C
  170 CONTINUE
C
C TERME :2*ALPHA*(.,.)ET 2*ALPHA*(Z,.) (CONDITION LIMITE)
C
      DO 174 K=1,6
      DELTA(K)=DELTA(K)*ALPHA
  174 CONTINUE
C
      DO 180 J=1,6
      NJ0=ITRI(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 180
      DO 181 I=1,6
      NI2=ITRI(I,NT)
      NI2=2*NI2
      NI1=NI2-1
      L=LL(I,J)
      DO 182 K=1,6
      FDU(NJ1)=FDU(NJ1)-C(K,L)*DELTA(K)*Z(NI1)
      FDU(NJ2)=FDU(NJ2)-C(K,L)*DELTA(K)*Z(NI2)
  182 CONTINUE
  181 CONTINUE
      JA=LBAU(NJ0+1)-NJ0
      DO 177 I=1,6
      NI0=ITRI(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 177
      IF(NI0.GT.NJ0) GO TO 177
      JA1=JA+NI0
      L=LL(I,J)
      DO 178 K=1,6
      ADIU(JA1)=ADIU(JA1)+C(K,L)*DELTA(K)
  178 CONTINUE
  177 CONTINUE
  180 CONTINUE
C
C
C TERME : (F,.)
C
C
C   CONTRIBUTION DE LA FORCE EXTERIEURE
C
      DO 130 J=1,6
      NJ=ITRI(J,NT)
      NJ=J21(NJ)
      CALL FFORC(FF1(J),FF2(J),X(NJ),Y(NJ))
      FF1(J)=FF1(J)*DELTA(J)
      FF2(J)=FF2(J)*DELTA(J)
  130 CONTINUE
      NJ2=ITRI(1,NT)*2
      NJ1=NJ2-1
      FFU(NJ1)=FFU(NJ1) + FF1(1) * C10
     +          - ( FF1(2) + FF1(3) ) * C60
     +          - FF1(5) * C15
      FFU(NJ2)=FFU(NJ2) + FF2(1) * C10
     +          - ( FF2(2) + FF2(3) ) * C60
     +          - FF2(5) * C15
      NJ2=ITRI(2,NT)*2
      NJ1=NJ2-1
      FFU(NJ1)=FFU(NJ1) + FF1(2) * C10
     +          - ( FF1(1) + FF1(3) ) * C60
     +          - FF1(6) * C15
      FFU(NJ2)=FFU(NJ2) + FF2(2) * C10
     +          - ( FF2(1) + FF2(3) ) * C60
     +          - FF2(6) * C15
      NJ2=ITRI(3,NT)*2
      NJ1=NJ2-1
      FFU(NJ1)=FFU(NJ1) + FF1(3) * C10
     +          - ( FF1(1) + FF1(2) ) * C60
     +          - FF1(4) * C15
      FFU(NJ2)=FFU(NJ2) + FF2(3) * C10
     +          - ( FF2(1) + FF2(2) ) * C60
     +          - FF2(4) * C15
      NJ2=ITRI(4,NT)*2
      NJ1=NJ2-1
      FFU(NJ1)=FFU(NJ1) + FF1(4) * C815
     +      + ( FF1(5) + FF1(6) ) * C415
     +          - FF1(3) * C15
      FFU(NJ2)=FFU(NJ2) + FF2(4) * C815
     +      + ( FF2(5) + FF2(6) ) * C415
     +          - FF2(3) * C15
      NJ2=ITRI(5,NT)*2
      NJ1=NJ2-1
      FFU(NJ1)=FFU(NJ1) + FF1(5) * C815
     +      + ( FF1(6) + FF1(4)) * C415
     +      - FF1(1) * C15
      FFU(NJ2)=FFU(NJ2) + FF2(5) * C815
     +      + ( FF2(6) + FF2(4)) * C415
     +      - FF2(1) * C15
      NJ2=ITRI(6,NT)*2
      NJ1=NJ2-1
      FFU(NJ1)=FFU(NJ1) + FF1(6) * C815
     +       + ( FF1(4) + FF1(5) ) * C415
     +       - FF1(2) * C15
      FFU(NJ2)=FFU(NJ2) + FF2(6) * C815
     +       + ( FF2(4) + FF2(5) ) * C415
     +       - FF2(2) * C15
C
  183 CONTINUE
C
C  ELEMENTS QUADRANGULAIRES DROITS
C
      NT2=0
  200 IF (NBQUAD.EQ.0) GO TO 300
      NT1=NT2+1
      NT2=NT2+NBQUAD
      DO 283 NT=NT1,NT2
C                      -1
C     CALCUL DE  ( DF )    ET  DU DETERMINANT
C
      DO 201 K=1,9
      DF11(K)=0.0D0
      DF12(K)=0.0D0
      DF21(K)=0.0D0
      DF22(K)=0.0D0
  201 CONTINUE
C
      DO 203 I=1,4
         NI1=IQUA(I,NT)
         NI1=J21(NI1)
         XX=X(NI1)
         YY=Y(NI1)
         DO 204 K=1,9
           DF11(K) = DF11(K) + DRCHA(2,I,K) * YY
           DF21(K) = DF21(K) - DRCHA(2,I,K) * XX
           DF12(K) = DF12(K) - DRCHA(1,I,K) * YY
           DF22(K) = DF22(K) + DRCHA(1,I,K) * XX
  204   CONTINUE
  203 CONTINUE
C
      DO 206 K=1,9
        DELTA(K) = DF11(K) * DF22(K) - DF12(K) * DF21(K)
  206 CONTINUE
C
C
C     MATRICES
C
      DO 270 K=1,9
C
C     GRADIENT DES FONCTIONS DE BASE ET DE LA CONDITION LIMITE
C
      DZ1X=0.
      DZ1Y=0.
      DZ2X=0.
      DZ2Y=0.
      DO 240 J=1,8
      GRAD(J,1)=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      GRAD(J,2)=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      NJ2=IQUA(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      Z1=Z(NJ1)
      Z2=Z(NJ2)
      DZ1X=DZ1X+Z1*GRAD(J,1)
      DZ2X=DZ2X+Z2*GRAD(J,1)
      DZ1Y=DZ1Y+Z1*GRAD(J,2)
      DZ2Y=DZ2Y+Z2*GRAD(J,2)
  240 CONTINUE
C
C TERME : (2/3 *ANU*(G(.),G(.)) ET (2./3)*ANU*(G(Z),G(.))
C
      COE1=COE0*POIDS(K)/DELTA(K)
      DO 260 J=1,8
      NJ0=IQUA(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 260
      FDU(NJ1)=FDU(NJ1)-COE1*(DZ1X*GRAD(J,1)+DZ1Y*GRAD(J,2))
      FDU(NJ2)=FDU(NJ2)-COE1*(DZ2X*GRAD(J,1)+DZ2Y*GRAD(J,2))
      JA=LBAU(NJ0+1)-NJ0
      DO 250 I=1,8
      NI0=IQUA(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 250
      IF(NI0.GT.NJ0) GO TO 250
      JA1=JA+NI0
      ADIU(JA1)=ADIU(JA1)+COE1*(GRAD(J,1)*GRAD(I,1)+GRAD(J,2)*GRAD(I,2))
  250 CONTINUE
  260 CONTINUE
C
  270 CONTINUE
C
C  TERME :2*ALPHA*(.,.)ET 2*ALPHA*(Z,.) (CONDITION LIMITE)
C ET FORCE EXTERIEURE
C
      DO 274 K=1,9
      DEL(K)=DELTA(K)*ALPHA*POIDS(K)
C     CALCUL DE LA FORCE EXTERIEURE
      XX=0.0
      YY=0.0
      DO 284 J=1,4
      NJ1=IQUA(J,NT)
      NJ1=J21(NJ1)
      XX = XX + RCHA(J,K)*X(NJ1)
      YY = YY + RCHA(J,K)*Y(NJ1)
  284 CONTINUE
      CALL FFORC(FF1(K),FF2(K),XX,YY)
  274 CONTINUE
C
      DO 280 J=1,8
      NJ0=IQUA(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      DO 275 K=1,9
      FFU(NJ1)=FFU(NJ1)+SCHA(J,K)*FF1(K)*DELTA(K)
      FFU(NJ2)=FFU(NJ2)+SCHA(J,K)*FF2(K)*DELTA(K)
  275 CONTINUE
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 280
      DO 281 I=1,8
      NI2=IQUA(I,NT)
      NI2=2*NI2
      NI1=NI2-1
      DO 282 K=1,9
      FDU(NJ1)=FDU(NJ1)-SCHA(I,K)*SCHA(J,K)*DEL(K)*Z(NI1)
      FDU(NJ2)=FDU(NJ2)-SCHA(I,K)*SCHA(J,K)*DEL(K)*Z(NI2)
  282 CONTINUE
  281 CONTINUE
      JA=LBAU(NJ0+1)-NJ0
      DO 277 I=1,8
      NI0=IQUA(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 277
      IF(NI0.GT.NJ0) GO TO 277
      JA1=JA+NI0
      DO 278 K=1,9
      ADIU(JA1)=ADIU(JA1)+SCHA(I,K)*SCHA(J,K)*DEL(K)
  278 CONTINUE
  277 CONTINUE
  280 CONTINUE
C
C
  283 CONTINUE
C
C  FIN DE L INTEGRATION SUR OMEGA
C
C
C
C   QUADRANGLES COURBES
C
  300 IF (NBQUAC.EQ.0) GO TO 400
      NT1=NT2+1
      NT2=NT2+NBQUAC
      DO 383 NT=NT1,NT2
C                      -1
C     CALCUL DE  ( DF )    ET  DU DETERMINANT
C
      DO 301 K=1,9
      DF11(K)=0.0D0
      DF12(K)=0.0D0
      DF21(K)=0.0D0
      DF22(K)=0.0D0
  301 CONTINUE
C
      DO 303 I=1,8
         NI1=IQUA(I,NT)
         NI1=J21(NI1)
         XX=X(NI1)
         YY=Y(NI1)
         DO 304 K=1,9
           DF11(K) = DF11(K) + DSCHA(2,I,K) * YY
           DF21(K) = DF21(K) - DSCHA(2,I,K) * XX
           DF12(K) = DF12(K) - DSCHA(1,I,K) * YY
           DF22(K) = DF22(K) + DSCHA(1,I,K) * XX
  304   CONTINUE
  303 CONTINUE
C
      DO 306 K=1,9
        DELTA(K) = DF11(K) * DF22(K) - DF12(K) * DF21(K)
  306 CONTINUE
C
C     MATRICES
C
      DO 370 K=1,9
C
C GRADIENT DES FONCTIONS DE BASE ET DE LA CONDITION LIMITE
C
      DZ1X=0.
      DZ1Y=0.
      DZ2X=0.
      DZ2Y=0.
      DO 340 J=1,8
      GRAD(J,1)=DF11(K)*DSCHA(1,J,K)+DF12(K)*DSCHA(2,J,K)
      GRAD(J,2)=DF21(K)*DSCHA(1,J,K)+DF22(K)*DSCHA(2,J,K)
      NJ2=IQUA(J,NT)
      NJ2=2*NJ2
      NJ1=NJ2-1
      Z1=Z(NJ1)
      Z2=Z(NJ2)
      DZ1X=DZ1X+Z1*GRAD(J,1)
      DZ2X=DZ2X+Z2*GRAD(J,1)
      DZ1Y=DZ1Y+Z1*GRAD(J,2)
      DZ2Y=DZ2Y+Z2*GRAD(J,2)
  340 CONTINUE
C
C TERME : (2/3 *ANU*(G(.),G(.)) ET (2./3)*ANU*(G(Z),G(.))
C
      COE1=COE0*POIDS(K)/DELTA(K)
      DO 360 J=1,8
      NJ0=IQUA(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 360
      FDU(NJ1)=FDU(NJ1)-COE1*(DZ1X*GRAD(J,1)+DZ1Y*GRAD(J,2))
      FDU(NJ2)=FDU(NJ2)-COE1*(DZ2X*GRAD(J,1)+DZ2Y*GRAD(J,2))
      JA=LBAU(NJ0+1)-NJ0
      DO 350 I=1,8
      NI0=IQUA(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 350
      IF(NI0.GT.NJ0) GO TO 350
      JA1=JA+NI0
      ADIU(JA1)=ADIU(JA1)+COE1*(GRAD(J,1)*GRAD(I,1)+GRAD(J,2)*GRAD(I,2))
  350 CONTINUE
  360 CONTINUE
C
  370 CONTINUE
C
C TERME :2*ALPHA*(.,.)ET 2*ALPHA*(Z,.) (CONDITION LIMITE)
C
C
      DO 374 K=1,9
      DEL(K)=DELTA(K)*ALPHA*POIDS(K)
C     CALCUL DE LA FORCE EXTERIEURE
      XX=0.0
      YY=0.0
      DO 384 J=1,8
      XX = XX + SCHA(J,K)*X(NJ1)
      YY = YY + SCHA(J,K)*Y(NJ1)
  384 CONTINUE
      CALL FFORC(FF1(K),FF2(K),XX,YY)
  374 CONTINUE
C
      DO 380 J=1,8
      NJ0=IQUA(J,NT)
      NJ2=2*NJ0
      NJ1=NJ2-1
      DO 375 K=1,9
      FFU(NJ1)=FFU(NJ1)+RCHA(J,K)*FF1(K)*DELTA(K)
      FFU(NJ2)=FFU(NJ2)+RCHA(J,K)*FF2(K)*DELTA(K)
  375 CONTINUE
      NJ0=JBU(NJ0)
      IF(NJ0.LE.0) GO TO 380
      DO 381 I=1,8
      NI2=IQUA(I,NT)
      NI2=2*NI2
      NI1=NI2-1
      DO 382 K=1,9
      FDU(NJ1)=FDU(NJ1)-SCHA(I,K)*SCHA(J,K)*DEL(K)*Z(NI1)
      FDU(NJ2)=FDU(NJ2)-SCHA(I,K)*SCHA(J,K)*DEL(K)*Z(NI2)
  382 CONTINUE
  381 CONTINUE
      JA=LBAU(NJ0+1)-NJ0
      DO 377 I=1,8
      NI0=IQUA(I,NT)
      NI0=JBU(NI0)
      IF(NI0.LE.0) GO TO 377
      IF(NI0.GT.NJ0) GO TO 377
      JA1=JA+NI0
      DO 378 K=1,9
      ADIU(JA1)=ADIU(JA1)+SCHA(I,K)*SCHA(J,K)*DEL(K)
  378 CONTINUE
  377 CONTINUE
  380 CONTINUE
  383 CONTINUE
C
C  FIN DE L INTEGRATION SUR OMEGA
C
C
  400 CONTINUE
C
      DO 820 J=1,NSTU
      IF(JBU(J).LE.0) GO TO 820
      NJ2=2*J
      NJ1=NJ2-1
      Z(NJ1)=FDU(NJ1)
      Z(NJ2)=FDU(NJ2)
  820  CONTINUE
C ZERO AU BORD
C
      DO 860 I=1,NSTU
      NJ1=2*I-1
      NJ2=NJ1+1
      IF(JBU(I).GT.0) GO TO 865
      FDU(NJ1)=0.
      FDU(NJ2)=0.
      GO TO 860
  865 FDU(NJ1)=FFU(NJ1)
      FDU(NJ2)=FFU(NJ2)
  860 CONTINUE
      END
