      SUBROUTINE AMSYMD(NODL,NDLEL,LVECT,LSUP,AA,LAA,A,MU5,LA,
     +       MU,NTDL,LIG,KOL,JCOEF)
C .....................................................................
C     BUT : ASSEMBLAGE VECTORIEL D'UNE MATRICE SYMETRIQUE
C     ---
C           TRAITEMENT DE LA PARTIE TRIANGULAIRE SUPERIEURE
C           DE A EN TERMES DE D.L.
C .....................................................................
      DIMENSION AA(LSUP,LAA),NODL(LSUP,NDLEL),A(LA),LIG(LVECT),
     +          KOL(LVECT),JCOEF(LVECT),MU(NTDL+1),MU5(LA)
      DOUBLE PRECISION AA,A
      IA = 0
      DO 1 J=1,NDLEL
      DO 1 I  = 1 ,J
          IA = IA+1
          DO 2 LV = 1,LSUP
             KOL(LV)      = MIN(NODL(LV,I),NODL(LV,J))
             LIG(LV)      = MAX(NODL(LV,I),NODL(LV,J))
             DO 22 K = MU(LIG(LV))+1,MU(LIG(LV)+1)
               IF  (KOL(LV) .EQ. MU5(K)) THEN
                JCOEF(LV) = K
                GO TO 2
               END IF
 22          CONTINUE
   2      CONTINUE
CDIR$ IVDEP
          DO 23 LV = 1,LSUP
             A(JCOEF(LV)) = A(JCOEF(LV)) + AA(LV,IA)
 23       CONTINUE
 1        CONTINUE
      END

