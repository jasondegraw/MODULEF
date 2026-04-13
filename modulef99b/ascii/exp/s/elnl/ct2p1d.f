      SUBROUTINE CT2P1D(NOTEL,DE,NONEU,X,Y,B,DSIG,NOPTIO,SGM,SGEM,
     +                  DSIGME,NC,NDL1,NP,NDC,NDSM)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT :  CALCUL DE LA MATRICE ELEMENTAIRE DES CONTRAINTES
C   ---------- 
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :   VIANO -REY   FAURE 
C  ....................................................................
      REAL X(*),Y(*)
      DOUBLE PRECISION DELTA,SDELT,X23,Y32,X21,X31,Y21,Y31,
     +     DSIG(*),B(*),DE(*),ELA(6),DSIGMA(3,6),DSIGME(*),
     +     SGEM(6),SGM(6)
C
      DIMENSION NONEU(*),MOTEL(1)
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      X21 = DBLE(X(2)) - DBLE(X(1))
      X31 = DBLE(X(3)) - DBLE(X(1))
      Y21 = DBLE(Y(2)) - DBLE(Y(1))
      Y31 = DBLE(Y(3)) - DBLE(Y(1))
      X23 = DBLE(X(2)) - DBLE(X(3))
      Y32 = DBLE(Y(3)) - DBLE(Y(2))
      DELTA  = X21*Y31 - X31*Y21
      SDELT = 1.D+00/DELTA
C
C CALCUL DE DE
C
      CALL TRTATA(DE,ELA,6*NBREMO)
      MOTEL(1)=NOTEL
      CALL E72ELA(MOTEL,ELA,DE)
      DO 10 J=1,6
        DE(J) = DE(J) * SDELT
  10  CONTINUE
C
C     CALCUL DES CONTRAINTES ELEMENTAIRES
C     -----------------------------------
      DSIGMA(1,1)=-DE(1)*Y32-DE(4)*X23
      DSIGMA(1,2)= DE(1)*Y31-DE(4)*X31
      DSIGMA(1,3)=-DE(1)*Y21+DE(4)*X21
      DSIGMA(1,4)=-DE(4)*Y32-DE(2)*X23
      DSIGMA(1,5)= DE(4)*Y31-DE(2)*X31
      DSIGMA(1,6)=-DE(4)*Y21+DE(2)*X21
C
      DSIGMA(2,1)=-DE(2)*Y32-DE(5)*X23
      DSIGMA(2,2)= DE(2)*Y31-DE(5)*X31
      DSIGMA(2,3)=-DE(2)*Y21+DE(5)*X21
      DSIGMA(2,4)=-DE(5)*Y32-DE(3)*X23
      DSIGMA(2,5)= DE(5)*Y31-DE(3)*X31
      DSIGMA(2,6)=-DE(5)*Y21+DE(3)*X21
C
      DSIGMA(3,1)=-DE(4)*Y32-DE(6)*X23
      DSIGMA(3,2)= DE(4)*Y31-DE(6)*X31
      DSIGMA(3,3)=-DE(4)*Y21+DE(6)*X21
      DSIGMA(3,4)=-DE(6)*Y32-DE(5)*X23
      DSIGMA(3,5)= DE(6)*Y31-DE(5)*X31
      DSIGMA(3,6)=-DE(6)*Y21+DE(5)*X21
C
      DO 700 K=1,3
      DSIG(K)=0.D+00
  700 CONTINUE
      DO 800 I=1,3
          II=2*NONEU(I)-1
          DO 800 K=1,3
          DSIG(K)=DSIG(K)+DSIGMA(K,I)*B(II)+DSIGMA(K,I+3)*B(II+1)
  800 CONTINUE
      CALL TRTATA(ELA,DE,6*NBREMO)
C
      IF(NOPTIO.NE.4) GOTO 1000
C
      DO 1 K=1,6
      SGM(K)=SGEM(K)
 1    CONTINUE
C
C AJOUTER LES CONTRAINTES INITIALES
      KNKK = NC*NP*NDL1
      DO 7 K =1,NC
         DO 7 KK =1,NP
       IND = KNKK + NDC + NDSM*(K-1) + NDSM*NC*(KK-1)
       DSIG(K) = DSIG(K) + DSIGME(IND)
 7    CONTINUE
C   
1000  RETURN
      END
