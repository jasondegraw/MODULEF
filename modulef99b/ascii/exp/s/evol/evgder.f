      SUBROUTINE EVGDER(M,MUA,AF,MUB,B,NCODB,F,ALFA,
     +                  U,US,NTDL,NDSM)
C  .........................................................
C   SUBROUTINE EVGDER
C  .........................................................
C   BUT   :CALCUL DE LA DERIVEE  M-1*F-M-1*K*U  (GEAR)
C  .........................................................
C   P.L.GEORGE .  INRIA  NOVEMBRE 1980
C  .........................................................
      DIMENSION M(*),MUA(*),AF(*),MUB(*),B(*),F(*),U(*),US(*)
      NIVEAU=3
      CALL APBEBR(NCODB,MUB,B,U,NDSM,NTDL,US)
      CALL DRCH1R(MUA,AF,US,NTDL,NDSM,NIVEAU,US)
      BETA=-1.000
      CALL CL2TBR(NTDL,ALFA,F,BETA,US,US)
      END
