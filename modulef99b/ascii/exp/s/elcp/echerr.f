      SUBROUTINE ECHERR(NOCAL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SUR,
     +                  LSUR,NSIG,SIG,DSIG)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: CALCUL DE LA MATRICE ELEMENTAIRE DE CONTRAINTES AU BARYCENTRE
C  ---  DE CHAQUE ELEMENT . ELEMENT TRIANGULAIRE DE PLAQUE , HERMITE
C       REDUIT 3 DEGRES DE LIBERTE PAR NOEUDS : W           FLECHE
C                                               RX = DW/DY  ROTATION X
C                                               RY =-DW/DX  ROTATION Y
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES : VOIR BROCHURE 95
C  ----------
C  SUR   : SUR(1) = YOUNG ; SUR(2) = POISSON ; SUR(3) = EPAISSEUR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : J.VAZEILLES CEBTP JANVIER 1983
C ....................................................................
      DOUBLE PRECISION P,H,A,Q,SUR,DSIG
      DOUBLE PRECISION X21,Y21,X31,Y31,E,HT,RNU,DD,DEL,D1,D2,D3,D4,D5
      DOUBLE PRECISION DS,X32,Y32
      DIMENSION X(3),Y(3),SUR(*),NSIG(10),SIG(2),DSIG(27),Q(27)
      COMMON/THELA0/INDICV,INDICS,INDICL,INDICP,X21,X31,X32,Y21,Y31,Y32,
     +              DEL,DS,HT,RNU,P(2,2,3),H(3,3),A(3,3),D1,D2,D3,D4,D5,
     +              DD,AA,BB,AL,BE,R1,AAL,BBE,DK,NN(920)
      DATA Q/2*0.666666666666666D0,0.133333333333333D+01,-1.D0,
     +0.333333333333333D0,-0.166666666666666D0,0.333333333333333D0,-1.D0
     +,-0.166666666666666D0,0.666666666666666D0,-0.13333333333333D+01,
     +-0.666666666666666D0,0.333333333333333D0,-0.33333333333333D0,0.5D0
     +,-1.D0,-0.333333333333333D0,-0.833333333333333D0,
     +-0.133333333333333D01,0.666666666666666D0,-0.666666666666666D0,
     +-0.333333333333333D0,-1.D0,-0.833333333333333D0,
     +-0.333333333333333D0,0.333333333333333D0,0.5D0/
C
      NTYTA    = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST= 12 + 27*NBREMO 
      NSTOC =-1
      IF(NOCAL.EQ.2) GO TO 110
      NINDI =1
      LSUR  = 3*NBREMO
      RETURN
  110 CONTINUE
      IF(INDICS.NE.0) GO TO 120
      X21=DBLE(X(2))-DBLE(X(1))
      X31=DBLE(X(3))-DBLE(X(1))
      X32=DBLE(X(3))-DBLE(X(2))
      Y21=DBLE(Y(2))-DBLE(Y(1))
      Y31=DBLE(Y(3))-DBLE(Y(1))
      Y32=DBLE(Y(3))-DBLE(Y(2))
      DEL=X21*Y31-X31*Y21
      INDICS=1
  120 CONTINUE
      P(1,1,1)=Y21
      P(1,2,1)=-X21
      P(2,1,1)=Y31
      P(2,2,1)=-X31
      P(1,1,2)=Y32
      P(1,2,2)=-X32
      P(2,1,2)=-Y21
      P(2,2,2)=X21
      P(1,1,3)=-Y31
      P(1,2,3)=X31
      P(2,1,3)=-Y32
      P(2,2,3)=X32
C DD=MODULE DE RIGIDITE A LA FLEXION
      E=SUR(1)
      HT=SUR(3)
      RNU=SUR(2)
      DD=E*HT*HT*HT/(12.*(1.-RNU*RNU))
      D1=X21*Y31+X31*Y21
      D5=DABS(DEL)
      D5=D5*D5
      DD=DD/D5
      NSIG(1)  = 1
      NSIG(2)  = 10
      NSIG(3)  = 12
      NSIG(4)  = 2
      NSIG(5)  = 2
      NSIG(6)  = 1
      NSIG(7)  = NTYTA
      NSIG(8)  = 3
      NSIG(9)  = 9
      NSIG(10) = 0
      SIG (1) = (X(1)+X(2)+X(3))/3.0
      SIG (2) = (Y(1)+Y(2)+Y(3))/3.0
      AA=X31*X31
      BB=Y31*Y31
      AL=X21*X21
      BE=Y21*Y21
      R1= DD*(1.-RNU)
      AAL=X31*X21
      BBE=Y31*Y21
      DK=-DD
      A(1,1)=DK*(BB+AA*RNU)
      A(2,1)=DK*(RNU*BB+AA)
      A(3,1)=   R1*X31*Y31
      A(1,2)=DK*(BE+AL*RNU)
      A(2,2)=DK*(RNU*BE+AL)
      A(3,2)=   R1*X21*Y21
      A(1,3)= 2.*(BBE+RNU*AAL)*DD
      A(2,3)= 2.*(RNU*BBE+AAL)*DD
      A(3,3)=-R1*D1
      DO 100 I=1,3
      K = 1 + 9 * (I-1)
      DSIG(K  ) = A(1,1)*Q(K  ) + A(1,2)*Q(K+1) + A(1,3)*Q(K+2)
      DSIG(K+1) = A(2,1)*Q(K  ) + A(2,2)*Q(K+1) + A(2,3)*Q(K+2)
      DSIG(K+2) = -( A(3,1)*Q(K  ) + A(3,2)*Q(K+1) + A(3,3)*Q(K+2) )
      DSIG(K+3) = A(1,1)*Q(K+3) + A(1,2)*Q(K+4) + A(1,3)*Q(K+5)
      DSIG(K+4) = A(2,1)*Q(K+3) + A(2,2)*Q(K+4) + A(2,3)*Q(K+5)
      DSIG(K+5) = A(3,1)*Q(K+3) + A(3,2)*Q(K+4) + A(3,3)*Q(K+5)
      DSIG(K+6) = A(1,1)*Q(K+6) + A(1,2)*Q(K+7) + A(1,3)*Q(K+8)
      DSIG(K+7) = A(2,1)*Q(K+6) + A(2,2)*Q(K+7) + A(2,3)*Q(K+8)
      DSIG(K+8) = A(3,1)*Q(K+6) + A(3,2)*Q(K+7) + A(3,3)*Q(K+8)
      AA=DSIG(K+3)
      DSIG(K+3)=AA*P(1,1,I)+DSIG(K+6)*P(2,1,I)
      DSIG(K+6)=AA*P(1,2,I)+DSIG(K+6)*P(2,2,I)
      AA=DSIG(K+4)
      DSIG(K+4)=AA*P(1,1,I)+DSIG(K+7)*P(2,1,I)
      DSIG(K+7)=AA*P(1,2,I)+DSIG(K+7)*P(2,2,I)
      AA=DSIG(K+5)
      DSIG(K+5)=-( AA*P(1,1,I)+DSIG(K+8)*P(2,1,I) )
  100 DSIG(K+8)=-( AA*P(1,2,I)+DSIG(K+8)*P(2,2,I) )
      END
