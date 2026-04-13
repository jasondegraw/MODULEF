      SUBROUTINE RENUEL(NE1,NTPOC1,NOP51,NE2,NTPOC,NOP52,IELREC,NE1RE,
     +                  NE2RE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TROUVER LES ELEMENTS AYANT AU MOINS UN POINT COMMUN
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION NTPOC1(*),NTPOC(*),NOP51(*),NOP52(*),IELREC(*)
  100 FORMAT(/' NOMBRE D''ELEMENTS DU MAILLAGE 1 CONCERNES : ',I6)
  110 FORMAT(' NOMBRE D''ELEMENTS DU MAILLAGE 2 CONCERNES : ',I6/)
      IMPRIM = IINFO('I')
      IMPRE = IINFO('BAVARD')
C  -------------------------------------------------------------------
C  ---                         MAILLAGE 1                          ---
C  -------------------------------------------------------------------
      IA = 1
      KELMOD  = 0
      DO 2 I=1,NE1
         IAIN = IA
         NMAE = NOP51(IA+1)
         NPO  = NOP51(IA+3)
         IA = IA + 4 + NPO + NMAE
         DO 1 J=1,NPO
            IPOI = NOP51(IAIN+3+J)
            IF ( NTPOC1(IPOI) .NE. 0 ) THEN
C           --- ELEMENT MODIFIABLE : SON ADRESSE   ---
               KELMOD = KELMOD + 1
               IELREC(KELMOD) = IAIN
               GO TO 2
            END IF
    1    CONTINUE
    2 CONTINUE
      NE1RE = KELMOD
C  -------------------------------------------------------------------
C  ---                         MAILLAGE 2                          ---
C  -------------------------------------------------------------------
      IA = 1
      DO 4 I=1,NE2
         IAIN = IA
         NMAE = NOP52(IA+1)
         NPO  = NOP52(IA+3)
         IA = IA + 4 + NPO + NMAE
         DO 3 J=1,NPO
            IPOI = NOP52(IAIN+3+J)
            IF ( NTPOC(IPOI) .NE. 0 ) THEN
C           --- ELEMENT MODIFIABLE : SON ADRESSE   ---
               KELMOD = KELMOD + 1
               IELREC(KELMOD) = IAIN
               GO TO 4
            END IF
    3    CONTINUE
    4 CONTINUE
      NE2RE = KELMOD - NE1RE
      IF ( IMPRE .GT. 4 ) THEN
         WRITE (IMPRIM,100) NE1RE
         WRITE (IMPRIM,110) NE2RE
      END IF
      END
