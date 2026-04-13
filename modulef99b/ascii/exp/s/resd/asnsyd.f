      SUBROUTINE ASNSYD(NODL,NDLEL,LVECT,LSUP,AA,LA1,LA2,A,LA,MU,NTDL,
     +                  LIG,KOL,JCOEF)
C .....................................................................
C     BUT : ASSEMBLAGE  D'UNE MATRICE NON SYMETRIQUE
C     ---
C .....................................................................
      DIMENSION AA(LSUP,LA1,LA2),NODL(LSUP,NDLEL),A(LA),LIG(LVECT),
     +          KOL(LVECT),JCOEF(LVECT),MU(NTDL+1)
      DOUBLE PRECISION AA,A
      DO 1 J=1,NDLEL
      DO 1 I  = 1 ,NDLEL
          DO 2 LV = 1,LSUP
             KOL(LV)      = NODL(LV,J)
             LIG(LV)      = NODL(LV,I)
             JCOEF(LV)    = NCMUNS(LIG(LV),KOL(LV),MU)
             A(JCOEF(LV)) = A(JCOEF(LV)) + AA(LV,I,J)
   2      CONTINUE
   1  CONTINUE
      END
