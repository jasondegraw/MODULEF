      SUBROUTINE CSAMAD(M,RAPORT,ISEQ,NPAGE,NFMUA,NEMUA,
     +                  NTDL,MUA3,MUA4,DMUA5,MAT4,MAT5,DMAT6,LE)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C VOIR CSAMAR ( BIBLIOTHEQUE RESR )
C      CSAMAD EN EST LA VERSION REELLE DOUBLE PRECISION
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA DECEMBRE 1979
C ......................................................................
      DOUBLE PRECISION DMUA5,DMAT6,S,DABS
      DIMENSION M(*),MUA3(*),MUA4(*),DMUA5(*),MAT4(*),MAT5(*),DMAT6(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   11 FORMAT(' %% ERREUR CSAMAD : DEBORDEMENT DE MAT5 ET DMAT6 AVANT',
     +' LA LIGNE',I12/'    REVOIR LA TAILLE DE M'/)
C
      L = 0
      I1 = 1
      MAT4(1) = 0
C
      DO 1 N = 1 , NPAGE
C
C        LECTURE DE LA PAGE NEMUA + N DE LA MATRICE DMUA5
C
         IF ( ISEQ .EQ. 1 ) THEN
            READ (NFMUA) LONG,(DMUA5(I),I=1,LONG/2)
         ELSE
            CALL LECDIR(NFMUA,NEMUA + N,DMUA5)
         END IF
         I2  = MUA3(N + 1)
         IA0 = MUA4( I1  )
         J1  = IA0 + 1
         IA  = 0
C
C        BOUCLE SUR LES LIGNES I1 A I2 DE LA PAGE LUE DANS DMUA5
C
         DO 2 I = I1 , I2
            J2  = MUA4(I + 1)
            S   = DMUA5(J2-IA0) * RAPORT
            S   = DABS( S )
            NJJ = I - J2
            DO 4 J = J1 , J2
               IA = IA + 1
               IF( DABS( DMUA5(IA) ) .LT. S) GOTO 4
C
C              LE COEFFICIENT EST STOCKE DANS DMAT6(L)
C
               L        = L + 1
               IF ( L .GT. LE ) THEN
                  WRITE (IMPRIM,11) J2
                  IF ( ISEQ .EQ. 0 ) CALL FERDIR(NFMUA,M)
                  CALL ARRET(87)
               END IF
               MAT5 (L) = NJJ + J
               DMAT6(L) = DMUA5(IA)
    4       CONTINUE
            MAT4(I + 1) = L
            J1 = J2 + 1
    2    CONTINUE
         I1 = I2 + 1
    1 CONTINUE
C
      LE = L
      END
