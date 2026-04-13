      SUBROUTINE ASSYMD(NODL,NDLEL,LVECT,LSUP,AA,LAA,A,LA,MU,NTDL,
     +                  LIG,KOL,JCOEF)
C .....................................................................
C     BUT : ASSEMBLAGE VECTORIEL D'UNE MATRICE SYMETRIQUE
C     ---
C           TRAITEMENT DE LA PARTIE TRIANGULAIRE SUPERIEURE
C           DE A EN TERMES DE D.L.
C .....................................................................
      DIMENSION AA(LSUP,LAA),NODL(LSUP,NDLEL),A(LA),LIG(LVECT),
     +          KOL(LVECT),JCOEF(LVECT),MU(NTDL+1)
      DOUBLE PRECISION AA,A
      IA = 0
      DO 1 J=1,NDLEL
      DO 1 I  = 1 ,J
          IA = IA+1
CDIR$ IVDEP
          DO 2 LV = 1,LSUP
             KOL(LV)      = MIN(NODL(LV,I),NODL(LV,J))
             LIG(LV)      = MAX(NODL(LV,I),NODL(LV,J))
             JCOEF(LV)    = MU(LIG(LV)+1) - LIG(LV) + KOL(LV)
             A(JCOEF(LV)) = A(JCOEF(LV)) + AA(LV,IA)
   2      CONTINUE
   1  CONTINUE
      END
