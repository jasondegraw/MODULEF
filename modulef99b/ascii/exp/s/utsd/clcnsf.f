      SUBROUTINE CLCNSF (NG5,NA,K,NS,NSF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  ...................................................................
C PROGRAMMEUR : F. HECHT - INRIA - 1983
      DIMENSION NG5(3,NA),K(NS)
      NSF = 0
      DO 1 IS=1,NS
         K(IS)=0
    1 CONTINUE
      DO 2 IA=1,NA
         IF(NG5(1,IA).LE.0) GOTO 2
         K(IABS(NG5(1,IA)))=1
         K(     NG5(2,IA) )=1
    2 CONTINUE
      DO 3 IS=1,NS
         IF(K(IS).NE.0) NSF=NSF+1
    3 CONTINUE
      END
