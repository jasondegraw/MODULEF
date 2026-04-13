       SUBROUTINE TA3COQ(Q)
C CALCUL DE Q(I,K,J,L)
C DIMENSION Q(9,3,9,3) ET Q(I1,I2,I3,I4) = ... ONT ETE REMPLACES PAR
C DIMENSION Q( 27,9,3) ET Q(I1+9*(I2-1), I3,I4) = ...
      DOUBLE PRECISION A(27),B(27),C(27),Q(27,9,3),QQ(729),
     +AI,AI1,AI2,BI,BI1,BI2,CI,CI1,CI2,
     +AJ,AJ1,AJ2,BJ,BJ1,BJ2,CJ,CJ1,CJ2,
     +S,BM,BM1,BM2,CM,CM1,CM2
      DATA A   /12.D0,8.D0,-6.D0,6.D0,3.D0,-4.D0,0.D0,1.D0,0.D0,-12.D0,-
     +4.D0,6.D0,
     +0.D0,1.D0,0.D0,-6.D0,-3.D0,2.D0,0.D0,-4.D0,0.D0,0.D0,-1.D0,0.D0,0.
     +D0,-1.D0,0.D0/,
     +B/8.D0,12.D0,-6.D0,1.D0,0.D0,0.D0,3.D0,6.D0,-4.D0,-4.D0,0.D0,0.D0,
     +-1.D0,0.D0,0.D0,
     +-1.D0,0.D0,0.D0,-4.D0,-12.D0,6.D0,-3.D0,-6.D0,2.D0,1.D0,0.D0,0.D0/
     +,C/+8.D0,+8.D0,-4.D0,3.D0,1.D0,-1.5D0,1.D0,3.D0,-1.5D0,-4.D0,-4.D0
     +,2.D0,
     +  1.D0,-1.D0,0.5D0,-3.D0,-1.D0,0.5D0,-4.D0,-4.D0,2.D0,-1.D0,-3.D0,
     +0.5D0,-1.D0,1.D0,0.5D0/
      K1=1
      K2=2
      K3=3
      DO 1 I=1,27,3
      IP=(I+2)/3
      AI=A(I)
      AI1=A(I+1)
      AI2=A(I+2)
      BI=B(I)
      BI1=B(I+1)
      BI2=B(I+2)
      CI=C(I)
      CI1=C(I+1)
      CI2=C(I+2)
      DO 2 J=I,27,3
      JP=(J+2)/3
      AJ=A(J)
      AJ1=A(J+1)
      AJ2=A(J+2)
      BJ=B(J)
      BJ1=B(J+1)
      BJ2=B(J+2)
      CJ=C(J)
      CJ1=C(J+1)
      CJ2=C(J+2)
      CALL PROD(AI,AI1,AI2,AJ,AJ1,AJ2,S)
      Q(IP+9*(K1-1), JP,K1)=S
      Q(JP+9*(K1-1), IP,K1)=Q(IP+9*(K1-1), JP,K1)
      CALL PROD(BI,BI1,BI2,BJ,BJ1,BJ2,S)
      Q(IP+9*(K2-1), JP,K2)=S
      Q(JP+9*(K2-1), IP,K2)=Q(IP+9*(K2-1), JP,K2)
      CALL PROD(CI,CI1,CI2,CJ,CJ1,CJ2,S)
      Q(IP+9*(K3-1), JP,K3)=S
      Q(JP+9*(K3-1), IP,K3)=Q(IP+9*(K3-1), JP,K3)
    2 CONTINUE
      DO 3 M=1,27,3
      MP=(M+2)/3
      BM=B(M)
      BM1=B(M+1)
      BM2=B(M+2)
      CM=C(M)
      CM1=C(M+1)
      CM2=C(M+2)
      CALL PROD(AI,AI1,AI2,BM,BM1,BM2,S)
      Q(IP+9*(K1-1), MP,K2)=S
      Q(MP+9*(K2-1), IP,K1)=Q(IP+9*(K1-1), MP,K2)
      CALL PROD(AI,AI1,AI2,CM,CM1,CM2,S)
      Q(IP+9*(K1-1), MP,K3)=S
      Q(MP+9*(K3-1), IP,K1)=Q(IP+9*(K1-1), MP,K3)
      CALL PROD (BI,BI1,BI2,CM,CM1,CM2,S)
      Q(IP+9*(K2-1), MP,K3)=S
      Q(MP+9*(K3-1), IP,K2)=Q(IP+9*(K2-1), MP,K3)
    3 CONTINUE
    1 CONTINUE
      END
