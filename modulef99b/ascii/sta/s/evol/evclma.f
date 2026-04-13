      SUBROUTINE EVCLMA(M,NFBDCL,NCL,NIVO,VTG,MUA,A,NCODA,
     +                  MUB,B,NCODB,DA,DB,NTDL,C)
C  ................................................................
C  SUBROUTINE EVCLMA
C  ................................................................
C   BUT :  COMBINAISON LINEAIRE DE 2 MATRICES A(PEUT ETRE DIAGONALE)
C      PRISE EN COMPTE DES CONDITIONS LIMITES SI NCL > 0
C      ET FACTORISATION DE CHOLESKY DU RESULTAT DANS C.
C  ................................................................
C  P.L. GEORGE  . INRIA   OCTOBRE 1980
C  ................................................................
      DOUBLE PRECISION DA,DB
      DIMENSION A(*),B(*),C(*),MUA(*),MUB(*),M(*)
      EPS=1.E-06
      NENTRE=0
      IF (NCODA.EQ.0) GO TO 1
      CALL A2SPR(NTDL,DA,MUA,A,DB,MUB,B,MUB,C)
      GO TO 2
    1 CONTINUE
      CALL A2DPR(NTDL,DA,MUA,A,DB,MUB,B,MUB,C)
    2 CONTINUE
      IF (NCL.EQ.0) GOTO 3
      NDSM = 1
      NPAS = 1
      CALL EVLIMI(M,NFBDCL,NIVO,VTG,MUB,NCODB,C,A,NPAS,NDSM,NTDL)
    3 CONTINUE
      CALL CHMC1R(MUB,C,NTDL,EPS,NENTRE,0,C,NRETOU)
      END
