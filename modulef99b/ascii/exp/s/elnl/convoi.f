        SUBROUTINE CONVOI(NOE,NDIM,NCLRL,IBDC5,NDLC,NVOI,LVOI)
C ...................................................................
C  BUT :
C  ---   CONSTRUCTION DES TABLEAUX NDLC ET NVOI DES
C        DL LIES A I PAR CONTACT (I EXCLU)
C -------------------------------------------------------------------
C  PROGRAMMEUR : PATRICK LE TALLEC (LCPC)  MARINA VIDRASCU (INRIA)
C -------------------------------------------------------------------
C        ENTREES  :
C        --------
C           NOE   : NOMBRE DE NOEUDS
C           NDIM  : DIMENSION DE L ESPACE
C           NCLRL : NOMBRE DE CL EN RELATION LINEAIRE
C           IBDC5 : TABLEAU 5 DE LA S.D BDCL
C        SORTIES  :
C        -------
C           NDLC  : NDLC(NOE*NDIM+1)
C                   NDLC(1)   = 0
C                   NDLC(I+1) = INDCE DANS NVOIS DU DERNIER D.L LIE
C                               AU NOEUD I PAR CONTACT
C           NVOI  : NVOI(NTDL) TABLEAU DES D.L EN CONNECTION
C           LVOI  : LONGUEUR DU TABLEAU NVOI
C -------------------------------------------------------------------
      DIMENSION IBDC5(*) , NDLC(*),NVOI(*)
C
C  1) CONSTRUCTION DE NDL
C     -------------------
C     --- INITIALISATION ---
C
      NTDL1 = NOE*NDIM+1
      DO 1 I = 1,NTDL1
    1    NDLC(I) = 0
C     --- BOUCLE SUR LES RELATIONS LINEAIRES ---
C
      IA5 = 0
      DO 2 L = 1,NCLRL
          NL = IBDC5(IA5+1)
          DO 20 JJ = 1,NL
              J = IBDC5(IA5+2*JJ)+NOE*(IBDC5(IA5+2*JJ+1)-1)
   20     NDLC(J+1) = NDLC(J+1)+NL-1
          IA5 = IA5+2*NL+1
    2 CONTINUE
C     --- BOUCLE SUR LES DL ---
C
      LVOI = 0
      DO 3 I = 2,NTDL1
           LVOI = LVOI+NDLC(I)
    3 NDLC(I) = LVOI
C
C  2) CONSTRUCTION DE NVOI
C     --------------------
C     --- INITIALISATION ---
      DO 5 I = 1,LVOI
    5    NVOI(I) = NTDL1
C
C     --- BOUCLE SUR LES RELATIONS LINEAIRES ---
C
      IA5 = 0
      DO 4 L = 1,NCLRL
         NL = IBDC5(IA5+1)
C        --- BOUCLE SUR LES DL DE LA RELATION ---
C
         DO 40 I = 1,NL
            II = IBDC5(IA5+2*I)+NOE*(IBDC5(IA5+2*I+1)-1)
            IF(NDLC(II+1) .GE. NDLC(II)+1) THEN
C              --- BOUCLE SUR LES DL DE LA RELATION
               DO 400 J = 1,NL
                  JJ = IBDC5(IA5+2*J)+NOE*(IBDC5(IA5+2*J+1)-1)
                  IF (JJ .LT. II) THEN
C                    --- BOUCLE SUR LES VOISINS DE I DEJA CALCULES
                      DO 4000 K = NDLC(II)+1,NDLC(II+1)
                          IF (JJ .EQ. NVOI(K)) GO TO 400
                          IF (JJ .LT. NVOI(K)) THEN
                               J1 = JJ
                               DO 4002 KK = K,NDLC(II+1)
                                  J2       = NVOI(KK)
                                  NVOI(KK) = J1
                                  J1       = J2
 4002                          CONTINUE
                               GO TO 400
                          END IF
 4000                 CONTINUE
                   END IF
  400          CONTINUE
           END IF
   40    CONTINUE
         IA5 = IA5+2*NL+1
    4 CONTINUE
C  3) ELIMINER LES NUMEROS INUTILES
C     -----------------------------
      KINU = 0
      IMIN = 0
      DO 10 I = 2,NTDL1
         IMAX = NDLC(I)
         IF (IMIN .EQ. IMAX) THEN
             NDLC(I) = NDLC(I-1)
             GO TO 10
         END IF
         DO 11 K = IMIN+1,IMAX
            IF (NVOI(K) .NE. NTDL1) THEN
               NVOI(K-KINU) = NVOI(K)
            ELSE
               KINU      = KINU + IMAX -K +1
               GO TO 12
            END IF
   11    CONTINUE
   12 IMIN = IMAX
      NDLC(I) = NDLC(I) - KINU
   10 CONTINUE
      LVOI = NDLC(NTDL1)
      END
