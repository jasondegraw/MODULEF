      SUBROUTINE RESOLX (IRESOL)
C
C***********************************************************************
C     BUT : CAUSIDA LOGICA DEL METODE DE RESOLUCION.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR,AITKEN,CDFROT,CDUNIL,CDUNS,CONDNS,LEMKE,
     .                 OC,PROF
      COMMON /CTFLOG/  PROF,CTFLO1,CDUNS,CDUNIL,CDFROT,ACTGFR,CTFLO2,
     .                 CONDNS,GSSUR,LEMKE,AITKEN,CTFLO3(4)
      COMMON /CTFAIO/  OC,CTFAI1,NFDATA,CTFAI2,NUMERO
C
C - - FORMATS
C
 1000 FORMAT (/' VOS SIATZ ENGANAT : IRESOL =',I3,'  CONVENT PAS...'/'  
     .DEMANDATZ D''EXPLICAS (?)...')
 1001 FORMAT (/'  VOUS VOUS ETES TROMPE : IRESOL =',I3,'  NE CONVIENT PA
     .S...'/'  DEMANDEZ DES EXPLICATIONS (?)...')
C
      IW    = IINFO ('I')
      IMPRE = IINFO ('BAVARD')
C
C - - QUESTIONS E EXPLICAS
C
      CALL QUEXG9
C
C - - CAUSIDA DE L'ALGORITME DE RESOUGUDA
C
      ASSIGN 1001 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      IF (CDUNIL)  THEN
         IF (.NOT.CDUNS)  THEN
            IF (PROF)  THEN
               IF (CDFROT)  THEN
                  NRESOL = 4
                  IF (.NOT.ACTGFR)  NRESOL = 5
                  NUMERO = 3
    1             CALL LEGENT (IRESOL)
                  IF (IRESOL.LT.1 .OR. IRESOL.GT.NRESOL)  THEN
                     WRITE (IW,IFORM)  IRESOL
                     GOTO 1
                  END IF
                  IF (IRESOL.EQ.2)  THEN
                     AITKEN = .TRUE.
                  ELSE IF (IRESOL.GT.2 .AND. IRESOL.LT.5)  THEN
                     CONDNS = .TRUE.
                     IF (IRESOL.EQ.3)  THEN
                        NUMERO = 8
                        CALL RESPON (AITKEN)
                     END IF
                     IF (IRESOL.EQ.4)  LEMKE = .TRUE.
                  END IF
               ELSE
                  NUMERO = 4
    2             CALL LEGENT (IRESOL)
                  IF (IRESOL.LT.1 .OR. IRESOL.GT.4)  THEN
                     WRITE (IW,IFORM)  IRESOL
                     GOTO 2
                  END IF
                  IF (IRESOL.EQ.2)  THEN
                     AITKEN = .TRUE.
                  ELSE IF (IRESOL.GT.2)  THEN
                     CONDNS = .TRUE.
                     IF (IRESOL.EQ.4)  LEMKE = .TRUE.
                  END IF
               END IF
            ELSE
               IF (CDFROT)  THEN
                  NRESOL = 4
                  IF (.NOT.ACTGFR)  NRESOL = 5
                  NUMERO = 5
    3             CALL LEGENT (IRESOL)
                  IF (IRESOL.GT.2 .AND. IRESOL.LT.NRESOL)  THEN
                     WRITE (IW,IFORM)  IRESOL
                     GOTO 3
                  END IF
                  IF (IRESOL.EQ.2)  AITKEN = .TRUE.
               ELSE
                  NUMERO = 6
    4             CALL LEGENT (IRESOL)
                  IF (IRESOL.GT.2)  THEN
                     WRITE (IW,IFORM)  IRESOL
                     GOTO 4
                  END IF
                  IF (IRESOL.EQ.2)  AITKEN = .TRUE.
               END IF
            END IF
         ELSE
            NUMERO = 7
    5       CALL LEGENT (IRESOL)
            IF (IRESOL.LT.3 .OR. IRESOL.GT.4)  THEN
                     WRITE (IW,IFORM)  IRESOL
                     GOTO 5
                  END IF
                  CONDNS = .TRUE.
                  IF (IRESOL.EQ.3)  THEN
                     NUMERO = 8
                     CALL RESPON (AITKEN)
                  ELSE
                     LEMKE = .TRUE.
                  END IF
         END IF
      ELSE
         IF (PROF)  THEN
            NUMERO = 2
    6       CALL LEGENT (IRESOL)
            IF (IRESOL.LT.0 .OR. IRESOL.GT.1)  THEN
               WRITE (IW,IFORM)  IRESOL
               GOTO 6
            END IF
         ELSE
            IRESOL = 1
         END IF
      END IF
C
      END
