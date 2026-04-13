      SUBROUTINE MB01B(A,M,IA)
C ......................................................................
C ......................................................................
C                MB01B
C ......................................................................
C APPELE PAR VMCON
C ......................................................................
C PROGRAMMEUR MODIF : D LEROY INRIA 954 90 20
C ......................................................................
C ###### 25/10/74 LAST LIBRARY UPDATE
      DIMENSION A(IA,*),IND(100),C(100)
      DIMENSION TAB1(20),TAB2(20)
      IF(M-1)99,2,3
    2 IF(A(1,1).NE.0.)A(1,1)=1./A(1,1)
      GO TO 99
    3 M1=M-1
      AMAX=0.
      DO 32 I=1,M
      IND(I)=I
      IF(ABS(A(I,1))-ABS(AMAX))32,32,31
   31 AMAX=A(I,1)
      IMAX=I
   32 CONTINUE
      ASSIGN 38 TO JUMP
      DO 41 J=1,M1
      IF(IMAX-J)35,35,33
   33 IW=IND(IMAX)
      IND(IMAX)=IND(J)
      IND(J)=IW
      DO 34 K=1,M
      W=A(IMAX,K)
      A(IMAX,K)=A(J,K)
      A(J,K)=W
   34 CONTINUE
   35 J1=J+1
      GO TO JUMP,(36,38)
   36 DO 37 I=J1,M
        JM1=J-1
        DO 137 IPRO=1,JM1
        TAB1(IPRO)=A(J,IPRO)
        TAB2(IPRO)=A(IPRO,I)
  137   CONTINUE
        CALL PROSCA(TAB1,TAB2,A(J,I),SOM,J-1,1)
        A(J,I)=SOM
   37 CONTINUE
   38 DIV=AMAX
      AMAX=0.
      ASSIGN 36 TO JUMP
      DO 40 I=J1,M
      A(I,J)=A(I,J)/DIV
        DO 140 IPRO=1,J
        TAB1(IPRO)=A(I,IPRO)
        TAB2(IPRO)=A(IPRO,J+1)
  140   CONTINUE
        CALL PROSCA(TAB1,TAB2,A(I,J+1),SOM,J,1)
        A(I,J+1)=SOM
       IF(ABS(A(I,J1))-ABS(AMAX))40,40,39
   39 AMAX=A(I,J1)
      IMAX=I
   40 CONTINUE
   41 CONTINUE
      DO 13 I1=1,M1
      I=M+1-I1
      I2=I-1
      DO 11 J1=1,I2
      J=I2+1-J1
      J2=J+1
      W1=-A(I,J)
      IF(I2-J2)10,9,9
    9   I2M=I2-J2+1
        DO 110 IPRO=1,I2M
        TAB1(IPRO)=A(J2+IPRO-1,J)
        TAB2(IPRO)=C(J2+IPRO-1)
  110   CONTINUE
        CALL PROSCA(TAB1,TAB2,W1,SOM,I2-J2+1,1)
        W1=SOM
   10   C(J)=W1
   11 CONTINUE
      DO 12 K=1,I2
      A(I,K)=C(K)
   12 CONTINUE
   13 CONTINUE
      DO 22 I1=1,M
      I=M+1-I1
      I2=I+1
      W=A(I,I)
      DO 20 J=1,M
      IF(I-J)14,15,16
   14 W1=0.
      GO TO 17
   15 W1=1.0
      GO TO 17
   16 W1=A(I,J)
   17 IF(I1-1)19,19,18
   18   MM2=M-I2+1
        DO 118 IPRO=1,MM2
        TAB1(IPRO)=A(I,I2+IPRO-1)
        TAB2(IPRO)=A(I2+IPRO-1,J)
  118   CONTINUE
        CALL PROSCA(TAB1,TAB2,W1,SOM,MM2,1)
        W1=SOM
   19   C(J)=W1
   20 CONTINUE
      DO 21 J=1,M
      A(I,J)=C(J)/W
   21 CONTINUE
   22 CONTINUE
      DO 26 I=1,M
   23 IF(IND(I)-I)24,26,24
   24 J=IND(I)
      DO 25 K=1,M
      STO=A(K,I)
      A(K,I)=A(K,J)
      A(K,J)=STO
   25 CONTINUE
      ISTO=IND(J)
      IND(J)=J
      IND(I)=ISTO
      GO TO 23
   26 CONTINUE
   99 RETURN
      END
