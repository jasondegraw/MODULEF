      SUBROUTINE COARBR (NG5,NA,K,NS,NNC,NNS,IOP)
C      PROGRAMMEUR HECHT INRIA 1983
      DIMENSION NG5(3,NA),K(NS)
      DO 10 IS=1,NS
       K(IS)=0
   10  CONTINUE
      DO 20 IA=1,NA
      IF(IOP.EQ.1.AND.NG5(1,IA).LE.0) GOTO 20
       K(IABS(NG5(1,IA)))=1
       K(     NG5(2,IA) )=1
   20  CONTINUE
      NNS=0
      DO 30 IS=1,NS
      NNS=NNS+K(IS)
      K(IS)=IS
   30 CONTINUE
      NNC=NNS
      DO 50 IA=1,NA
       IS1=NG5(1,IA)
       IS2=NG5(2,IA)
       IF(IOP.EQ.1.AND.IS1.LE.0) GOTO 50
       IS1=IABS(IS1)
       NR1=K(IS1)
       NR2=K(IS2)
       IF(NR1.EQ.NR2) GOTO 50
       NNC=NNC-1
       DO 40 IS=1,NS
        IF(K(IS).EQ.NR1) K(IS)=NR2
   40   CONTINUE
   50 CONTINUE
      END
