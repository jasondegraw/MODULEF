      SUBROUTINE AMNSYD(NODL,NDLEL,LVECT,LSUP,AA,LA1,LA2,A,MU5,LA,
     +       MU,NTDL,LIG,KOL,JCOEF)
C .....................................................................
C     BUT : ASSEMBLAGE VECTORIEL D'UNE MATRICE NON  SYMETRIQUE
C     ---
C .....................................................................
      DIMENSION AA(LSUP,LA1,LA2),NODL(LSUP,NDLEL),A(LA),LIG(LVECT),
     +          KOL(LVECT),JCOEF(LVECT),MU(NTDL+1),MU5(LA)
      DOUBLE PRECISION AA,A
      DO 1 J = 1,NDLEL
      DO 1 I = 1,NDLEL
C
          DO 2 LV = 1,LSUP
             KOL(LV)      = NODL(LV,J)
             LIG(LV)      = NODL(LV,I)
             DO 22 K = MU(LIG(LV))+1,MU(LIG(LV)+1)
               IF  (KOL(LV) .EQ. MU5(K)) THEN
                JCOEF(LV) = K
                GO TO 2
               END IF
 22          CONTINUE
   2      CONTINUE
CDIR$ IVDEP
          DO 23 LV = 1,LSUP
             A(JCOEF(LV)) = A(JCOEF(LV)) + AA(LV,I,J)
 23       CONTINUE
 1        CONTINUE
      END

