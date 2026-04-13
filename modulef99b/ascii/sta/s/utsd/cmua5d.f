      SUBROUTINE CMUA5D(NTDL,IAMAT4,LAMAT5,IAMAT5,DAMAT6,NBLOC,MUA3,
     +           MUA4,LPAGE,NBREMO,DMUA5,NFMUAD,NEMUA)
      DOUBLE PRECISION DAMAT6,DMUA5
      DIMENSION IAMAT4(NTDL+1),MUA4(NTDL+1), IAMAT5(LAMAT5),
     +          DAMAT6(LAMAT5),DMUA5(LPAGE/NBREMO),MUA3(NBLOC+1)
C
      IAMAT = 1
      NMIN  = 1
      DO 1 IB = 1,NBLOC
         NMAX  = MUA3(IB+1)
         IAMUA = 1
         CALL AZEROD(1,1,LPAGE/NBREMO,DMUA5)
         DO 2 ICOL = NMIN,NMAX
            L1 = IAMAT5(IAMAT)
            L  = L1
            DO 2 LIG = L1,ICOL
               IF (LIG .EQ. L) THEN
                  DMUA5(IAMUA) = DAMAT6(IAMAT)
                  IAMUA        = IAMUA + 1
                  IAMAT        = IAMAT + 1
                  L            = IAMAT5(IAMAT)
               ELSE
                  DMUA5(IAMUA) = 0.
                  IAMUA        = IAMUA + 1
               END IF
    2    CONTINUE
         NMIN = NMAX + 1
         CALL ECRDIR(NFMUAD,NEMUA+IB,DMUA5)
    1 CONTINUE
      END
