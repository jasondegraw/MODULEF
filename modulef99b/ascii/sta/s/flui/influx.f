      SUBROUTINE INFLUX(NOMELE)
C            NOMELE = 1 => 4P1 (P1 ISO P2)
C            NOMELE = 2 =>  P2 OU Q2
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      COMMON /XXFLUX/ALPHA,BETA,ALPBET
      DOUBLE PRECISION ALPHA,BETA,ALPBET
      IF(NOMELE.EQ.1) GOTO 1
      IF(NOMELE.EQ.2) GOTO 2
      PRINT 1000,NOMELE
 1000 FORMAT(1X,'TYPE D  ELEMENT NON DEFINI (LES TYPES SONT :',/
     +' 1 (4P1/ OU 2 (P2 OU Q2/'/' STOP DANS INFLUX'/
     +' LE TYPE DONNE EST ',I9)
      STOP
    2 ALPHA=1.D0/6.D0
      BETA=2.D0/3.D0
      ALPBET=.25D0
      RETURN
    1 ALPHA=.25D0
      BETA=.5D0
      ALPBET=.5D0
      END
