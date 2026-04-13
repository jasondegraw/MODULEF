      SUBROUTINE CARETE (NU,NT,NS,MA,NA,NAF,K,LMA)
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      DIMENSION NU(3,NT),MA(3,*),K(NS)
      DIMENSION KA(2,3)
      DATA KA/1,2,2,3,3,1/
      NA=0
      DO 10 I=1,NS
   10   K(I)=0
      DO 100 IT=1,NT
       DO 100 IS=1,3
        K1=NU(KA(1,IS),IT)
        K2=NU(KA(2,IS),IT)
        KX=MAX(K1,K2)
        KI=MIN(K1,K2)
        IP=K(KX)
        IP1=0
   20    IF(IP.EQ.0) GOTO 60
         IP1=IP
         IP=MA(3,IP)
         IF(MA(1,IP1).NE.KI.AND.MA(2,IP1).NE.KI) GOTO 20
         MA(1,IP1)=-MA(1,IP1)
         GOTO 100
   60   CONTINUE
        IF(LMA.LE.NA*3) GOTO 10000
        NA=NA+1
        MA(1,NA)=K1
        MA(2,NA)=K2
        MA(3,NA)=0
        IF(IP1.EQ.0) THEN
         K(KX)=NA
         ELSE
         MA(3,IP1)=NA
         END IF
  100 CONTINUE
      NAF=0
      DO 200 IA=1,NA
       IF(MA(1,IA).LT.0) THEN
        MA(1,IA)=-MA(1,IA)
        MA(3,IA)=0
        ELSE
        MA(3,IA)=1
        NAF=NAF+1
        END IF
  200 CONTINUE
      LMA=NA*3
      RETURN
10000 CONTINUE
      CALL ARRET(10000)
      STOP
      END
