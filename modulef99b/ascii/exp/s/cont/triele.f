      SUBROUTINE TRIELE (LINDIC,INDIC,NELR,NPARAM,NNCV,NBNZA)
C
C***********************************************************************
C     BUT : RECONNAISSANCE DES 10 PREMIERS ELEMENTS OU DES ELEMENTS DE
C           CONTACT S'IL Y A CONTACT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1991                :
C-----------------------------------------------------------------------
C
      LOGICAL         CDUNIL,PRESEN
      INTEGER         INDIC(*),NBNZA(2,*),NELR(7,*),NNCV(2,*),
     .                NPARAM(3,NE)
      COMMON /CTFPAR/ CTFPA1(2),NE,CTFPA2(2),NBZC,CTFPA3,NBNC,CTFPA4,
     .                NEF,CTFPA5(5)
      COMMON /CTFLOG/ CTFLO1(3),CDUNIL,CTFLO2(11)
C
      IF (CDUNIL)  THEN
         LINDIC = 0
         IDEB   = 1
         DO 4 I=1,NBZC
         NUREFA = NNCV(2,IDEB)
         DO 3 J=1,NEF
         NUMEL  = NELR(1,J)
         IF (NPARAM(3,NUMEL).EQ.2)  THEN
            IF (NELR(2,J).EQ.NUREFA .OR. NELR(3,J).EQ.NUREFA
     .                              .OR. NELR(4,J).EQ.NUREFA)  THEN
               PRESEN = .FALSE.
               DO 1 K=1,LINDIC
               IF (INDIC(K).EQ.NUMEL)  THEN
                  PRESEN = .TRUE.
                  GOTO 2
               END IF
    1          CONTINUE
    2          IF (.NOT.PRESEN)  THEN
                  LINDIC        = LINDIC + 1
                  INDIC(LINDIC) = NUMEL
               END IF
            END IF
         END IF
    3    CONTINUE
    4    IDEB = IDEB + NBNZA(1,I)
*
         DO 5 I=1,LINDIC-1
         DO 5 J=1,LINDIC-I
         L = J + 1
         IF (INDIC(J).GT.INDIC(L))  THEN
            NUMEL    = INDIC(J)
            INDIC(J) = INDIC(L)
            INDIC(L) = NUMEL
         END IF
    5    CONTINUE
      ELSE
         LINDIC = MIN0 (10,NE)
         DO 6 I=1,LINDIC
    6    INDIC(I) = I
      END IF
C
      END
