      SUBROUTINE WAITS(SECOND)
      REAL SECOND
C ......................................................................
C PAUSE D'UN CERTAIN NOMBRE DE SECONDE
C ......................................................................
C ENTREE:
C     DIXIEM : NOMBRE DE SECONDE
C ......................................................................
C     A.GOLGOLAB    INRIA AOUT 1989
C ......................................................................
C
      DOUBLE PRECISION  DINFO,INIT,COURAN,DIFF
C
      INIT = DINFO('HORLOGE')
      DIFF = 0.D0
C
    1 CONTINUE
      IF ( DIFF .LT. SECOND ) THEN
         COURAN = DINFO('HORLOGE')
         DIFF = COURAN - INIT
         GOTO 1
      ENDIF
      END
