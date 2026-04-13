      SUBROUTINE CMUA(MUA4V,RMUA5V,IND,RMUA5 ,MUA4,INDEX,NMMAPB)
C **********************************************************************
C
C     COSTRUISCE LA SD MUA PER LA RISOLUZIONE DEI SISTEMI INTERMEDI
C
C **********************************************************************
      DIMENSION MUA4V(*),RMUA5V(*),IND(*),RMUA5(*),MUA4(*)
      NMMAPB=0
      DO 30 I=1,INDEX
      INDIC=0
      DO 30 J=1,I
      I1=IND(I)
      J1=IND(J)
      IF(J1.GT.I1) GOTO 31
      GOTO 32
   31 I2=J1
      J1=I1
      I1=I2
   32 IP=I1+1
      IDIF=MUA4V(IP)-MUA4V(I1)
      IN=I1-IDIF
      IF(J1.LE.IN) GOTO 33
      IZ=MUA4V(I1)+J1-IN
      Z=RMUA5V(IZ)
      GOTO 34
   33 Z=0.
   34 IF(INDIC) 35,35,37
   35 IF(Z.EQ.0.) GOTO 30
      INDIC=1
   37 NMMAPB=NMMAPB+1
      IF(J.EQ.I) MUA4(I+1)=NMMAPB
      RMUA5(NMMAPB)=Z
   30 CONTINUE
C      IP=INDEX+1    OPTIM
      END
