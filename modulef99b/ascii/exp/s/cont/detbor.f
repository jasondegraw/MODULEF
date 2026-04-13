      SUBROUTINE DETBOR (NOP,NELR,NPARAM,NBNZA,NNCV,NBORD)
C
C***********************************************************************
C     BUT : DETERMINATION DE LA NATURE 'DE BORD' (-1) OU 'NON DE BORD'
C           (1) DES NOEUDS EXTREMES DE CHAQUE ZONE DE CONTACT, EN VUE
C           DE LA DETERMINATION DES DENSITES DE FORCES A LA SOLUTION.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C                               MODIFICATION JUILLET 1990              :
C-----------------------------------------------------------------------
C
      INTEGER         DEB,FIN,NNCV(2,NBNC),NBNZA(2,NBZC),NBORD(2,NBZC),
     .                NELR(7,NEFR),NONOD(4),NOP(3,NE),NPARAM(3,NE),ZONE
      COMMON /CTFPAR/ CTFPA1(2),NE,CTFPA2(2),NBZC,CTFPA3,NBNC,CTFPA4,
     .                NEFR,CTFPA5(5)
C
      FIN = 0
      DO 10 ZONE=1,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEB = FIN+1
      FIN = FIN+NBNDZ
C-----------------------------------------------------------------------
C     S'IL N'Y A QU'UN SEUL NOEUD DANS LA ZONE, DONNER SA SITUATION
C-----------------------------------------------------------------------
      IF (NBNDZ.EQ.1)  THEN
         CALL LIBENT (NBORD(1,ZONE))
         NBORD(2,ZONE) = NBORD(1,ZONE)
         GO TO 10
      END IF
C-----------------------------------------------------------------------
C     PREMIER NOEUD DE LA ZONE : NDEXTR
C-----------------------------------------------------------------------
      NDEXTR  = NNCV(1,DEB)
      IPRE    = DEB+1
      KK      = 1
C-----------------------------------------------------------------------
C     POINT DE RETOUR :                    < ---------------------------
C     NOEUD DE CONTACT LE PLUS PROCHE : NDPREC
C-----------------------------------------------------------------------
    1 NDPREC = NNCV(1,IPRE)
      NUMREF = IABS (NNCV(2,IPRE))
C-----------------------------------------------------------------------
C     RECHERCHE DU NUMERO DE L'ELEMENT AYANT UNE ARETE REFERENCEE COMME
C     NDPREC (IL SE POURRAIT QUE NDEXTR N'AIE PAS LA MEME REFERENCE...)
C     ET QUI EST CONNECTE A NDEXTR ET NDPREC
C-----------------------------------------------------------------------
      DO 4 I=1,NEFR
      NUMEL = NELR(1,I)
      IF (NPARAM(3,NUMEL).EQ.2)  THEN
         DO 3 J=2,4
         IF (NELR(J,I).EQ.NUMREF)  THEN
            DO 2 K=1,3
    2       NONOD(K) = NOP(K,NUMEL)
            NONOD(4) = NONOD(1)
            IF (     (NONOD(J-1).EQ.NDEXTR .AND. NONOD(J).EQ.NDPREC)
     .          .OR. (NONOD(J-1).EQ.NDPREC .AND. NONOD(J).EQ.NDEXTR))
     .           GOTO 5
         END IF
    3    CONTINUE
      END IF
    4 CONTINUE
C-----------------------------------------------------------------------
C     RECHERCHE D'UN ELEMENT A ARETES REFERENCEES, AYANT UNE ARETE DE
C     REFERENCE NUMREF ET CONNECTE A NDEXTR, HORMIS NUMEL
C-----------------------------------------------------------------------
    5 NBORD(KK,ZONE) = -1
      DO 8 I=1,NEFR
      NEL = NELR(1,I)
      IF (NEL.NE.NUMEL)  THEN
         IF (NPARAM(3,NEL).EQ.2)  THEN
            DO 7 J=2,4
            IF (NELR(J,I).EQ.NUMREF)  THEN
               DO 6 K=1,3
    6          NONOD(K) = NOP(K,NEL)
               NONOD(4) = NONOD(1)
               IF (NONOD(J-1).EQ.NDEXTR .OR. NONOD(J).EQ.NDEXTR)  THEN
                  NBORD(KK,ZONE) = 1
                  GOTO 9
               END IF
            END IF
    7       CONTINUE
         END IF
      END IF
    8 CONTINUE
C-----------------------------------------------------------------------
C     DERNIER NOEUD DE LA ZONE : NDEXTR
C-----------------------------------------------------------------------
    9 IF (KK.EQ.2)  GO TO 10
      NDEXTR  = NNCV(1,FIN)
      IPRE    = FIN-1
      KK      = 2
      GOTO 1
C
   10 CONTINUE
C
      END
