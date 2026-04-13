      SUBROUTINE CONSAC(TARET,CRITER,IARET,NOPO,NPO,NCGE,NOP5,IAR,
     +                   NCODE,LONG)
C *********************************************************************
C    BUT : CONSTRUCTION DES ARETES DANS LE CAS D'UN ELEMENT COURBE
C    ----
C *********************************************************************
C    EN ENTREE : NOPO,NPO,NCGE,NOP5,NCGE,IAR :CARACTERISTIQUE ISSUES DE
C                CLMAIA DE L'ELEMENT EN COURS DE TRAITEMENT
C                NCODE : CODE POUR LE CRITERE
C    EN SORTIE : TARET : TABLEAU DES ARETES (CF CONSAR)
C                CRITERE TABLEAU DU CRITERE
C                 IARET :NUMERO DE L'ARETE EN ENTREE ET EN SORTIE
C *********************************************************************
C    B .MULLER INRIA 87
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION TARET(4,*),CRITER(LONG,2),NOPO(*),NOP5(*),
     +          IFARET(2,12,2:9),KF(2)
      INTEGER TARET,CRITER
      DATA IFARET/ 1, 2,  22*0,
     +             1, 2,  2, 3,  3, 1, 18*0,
     +             1, 2,  2, 3,  3, 4,  4, 1, 16*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 4,  3, 4, 12*0,
     +             1, 2,  2, 3,  3, 1,  1, 4,  2, 5,  3, 6,  4, 5,
     +             5, 6,  6, 4, 6*0,
     +             1, 2,  2, 3,  3, 4,  4, 1,  1, 5,  2, 6,  3, 7,
     +             4, 8,  5, 6,  6, 7,  7, 8,  8, 5,
     +             24*0,
     +             1, 2,  2, 3,  20*0/
      NBSOM = NBSOME(NCGE)
      IF (NCGE .EQ. 2) THEN
        NBNOPA = NPO - NBSOM
      ELSE
        NBNOPA = (NPO-NBSOM) /NBARET(NCGE)
      ENDIF
      NARET = NBAREG(NCGE)
      DO 10 IL = 1 , NARET
         NS1 = IFARET(1,IL,NCGE)
         NS2 = IFARET(2,IL,NCGE)
         DO 20 IS = 1 , NBNOPA + 1
            IARET = IARET + 1
            IF (IS .EQ. 1) THEN
               KF(1) = NOPO(NS1)
               NSI   = NBSOM + NBNOPA*(IL -1) + IS
               KF(2) = NOPO(NSI)
            ELSE IF ( IS .EQ. NBNOPA + 1) THEN
               NSI   = NBSOM + NBNOPA*(IL - 1)  + NBNOPA
               KF(1) = NOPO(NSI)
               KF(2) = NOPO(NS2)
            ELSE
               NSI   =  NBSOM + NBNOPA*(IL - 1)  + IS
               KF(1) = NOPO(NSI -1)
               KF(2) = NOPO(NSI)
            ENDIF
            IF ( IAR .EQ. 0 ) THEN
               NREFS = 0
            ELSE
               NREFS = NOP5(IAR+IL-1)
            END IF
            TARET(1,IARET) = KF(1)
            TARET(2,IARET) = KF(2)
            TARET(3,IARET) = NREFS
          CRITER(IARET,1) = MIN(NOPO(NS1),NOPO(NS2)) + NCODE *
     +                     MAX(NOPO(NS1),NOPO(NS2))
          CRITER(IARET,2) = -1
   20     CONTINUE
   10  CONTINUE
       END
