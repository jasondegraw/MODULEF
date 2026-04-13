      SUBROUTINE GRAD(L,LL,NOE,U,NU,GR,PHI,NNOD,NPOIN,NDIM,IEAXI)
C *******************************************************************
C
C              SOUS-PROGRAMME GRAD
C              -------------------
C
C *******************************************************************
C CE S.P EST APPELE PAR MULTI MODULE GDEFIN
C ...................................................................
      DOUBLE PRECISION U,GR,PHI,PHI1I
      DIMENSION U(NOE,*),NU(NNOD,*),PHI(NPOIN,NNOD,NDIM,*),GR(NDIM,NDIM)
C
C     COMPUTATION OF GRADU ONE POINT INTEGRATION
C
      IF(IEAXI.EQ.0) THEN
      DO 1 K = 1,NDIM
      DO 1 J = 1,NDIM
           PHI1I = 0.
           DO 31 I = 1,NNOD
              NI    = NU(I,L)
              PHI1I = PHI1I + U(NI,J) * PHI(LL,I,K,L)
   31      CONTINUE
           GR(J,K) = PHI1I
    1 CONTINUE
      ELSE
           DO 4 J=1,3
    4      GR(J,3)=0.
           DO 2 K=1,NDIM-1
           DO 2 J=1,NDIM
                PHI1I=0.
                DO 20 I=1,NNOD
                     NI=NU(I,L)
   20           PHI1I=PHI1I+U(NI,J)*PHI(LL,I,K,L)
                GR(J,K)=PHI1I
    2      CONTINUE
           DO 3 I=1,NNOD
               NI=NU(I,L)
               GR(3,3)=GR(3,3)+U(NI,1)*PHI(LL,I,3,L)
               GR(1,3)=GR(1,3)-U(NI,3)*PHI(LL,I,3,L)
    3      CONTINUE
      END IF
      END
