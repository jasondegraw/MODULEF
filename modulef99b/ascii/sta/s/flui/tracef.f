      SUBROUTINE TRACEF(IF,S,NU,LL,LM,ITM,ISM,NM)
      DIMENSION IF(*),S(2,*),NU(6,*),ITM(*),ISM(*),LL(*),LM(*),IP(3)
      DATA IP/2,3,1/
      DO 1 IM = 1 , NM
      I=LM(IM)
      IF(IF(I).LE.0) GO TO 1
      IM2=IM*2-1
      JT=ITM(IM2)
      K =ISM(IM2)
      KP=IP(K)
      IA=NU(K,JT)
      IB=NU(KP,JT)
      ISA=LL(IA)
      ISB=LL(IB)
      XA=S(1,ISA)
      YA=S(2,ISA)
      XB=S(1,ISB)
      YB=S(2,ISB)
      CALL TRAS(XA,YA,0)
      CALL TRAS(XB,YB,1)
    1 CONTINUE
      END
