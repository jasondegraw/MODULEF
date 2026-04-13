      SUBROUTINE GYPT05 (M)
C
C***********************************************************************
C     BUT : DESCRIURE LA RESOLUCION.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, FEVRIER 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER*72     NOMNOP
      LOGICAL          IMPCON,OC
      INTEGER          M(*)
      COMMON /CTFPAR/  CTFPA1(2),NE,CTFPA2(12)
      COMMON /CTFAIO/  OC,CTFAI1,NFDATA,CTFAI2,NUMERO
C
 1000 FORMAT (25(/),20X,'METODE DE RESOLUCION'/20X,20(1H-)//)
 1001 FORMAT (25(/),20X,'METHODE DE RESOLUTION'/20X,21(1H-)//)
 1002 FORMAT (///1X,71(1H-)/1X,A/1X,'ES LEST... ',60(1H-)//)
 1003 FORMAT (///1X,71(1H-)/1X,A/1X,'EST PRET... ',59(1H-)//)
C
      IW    = IINFO ('I')
      IMPRE = IINFO ('BAVARD')
      ASSIGN 1001 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      WRITE (IW,IFORM)
C
C - - CAUSIDA DE L'ALGORITME DE RESOUGUDA
C
      CALL RESOLX (IRESOL)
C
C - - COMPLEMENTS DE DONADAS
C
      IF (IRESOL.GE.1 .AND. IRESOL.LE.3)  THEN
         CALL RES1GS (IRESOL)
      ELSE IF (IRESOL.EQ.4 .OR. IRESOL.EQ.5)  THEN
         CALL RES2GC (IRESOL)
      END IF
C
C - - IMPRESSIONS DE LAS CONSTRENCHAS
C
      CALL QUEXGC
C
      LINDIC = 0
      IMPCON = .FALSE.
      IF (IMPRE.LT.10)  THEN
         NUMERO = 1
         CALL RESPON (IMPCON)
         IF (IMPCON)  THEN
            NUMERO = 2
            CALL LEGENT (LINDIC)
            IF (LINDIC.GT.NE)  LINDIC = NE
            IF (LINDIC.GT.0)  THEN
               CALL READRE (1,'**T0',IALIND,LINDIC,M,NSS)
               NUMERO = 3
               CALL LEELEM (LINDIC,M(IALIND))
            END IF
         END IF
      END IF
C
C - - ESCRITURA DE LAS DONADAS
C
      CALL PRIN05 (IRESOL,IMPCON,LINDIC,M(IALIND))
C
C - - PER FINIR
C
      IF (IMPCON)  THEN
         IF (LINDIC.GT.0)  CALL TUER ('**T0',M)
      END IF
C
      INQUIRE (UNIT=NFDATA,NAME=NOMNOP)
      ASSIGN 1003 TO IFORM
      IF (OC)  ASSIGN 1002 TO IFORM
      WRITE (IW,IFORM)  NOMNOP
C
      END
