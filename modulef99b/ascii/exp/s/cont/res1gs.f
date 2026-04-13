      SUBROUTINE RES1GS (IRESOL)
C
C***********************************************************************
C     BUT : DONADA DE LOS PARAMETRES DE LA RESOLUCION GAUSS-SEIDEL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      LOGICAL          AITKEN,ALQUAI,CDUNS,ETURES,GSSUR,OC
      DOUBLE PRECISION EPS,OMEGA,OMEGA1,OMEGA2
      COMMON /CTFPAR/  CTFPA1,NOE,CTFPA2(5),NBNC,CTFPA3(7)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(5),GSSUR,CTFLO3,AITKEN,
     .                 CTFLO4(4)
      COMMON /CTFRES/  CTFRE1(4),MAXITR,MINITR,ISR,NBIRON,OMEGA,OMEGA1,
     .                 OMEGA2,CTFRE2(2),EPS,CTFRE3(3)
      COMMON /CTFINT/  CTFIN1(9),ETURES,CTFIN2
      COMMON /CTFMMG/  CTFMM1(3),ITPLUS,CTFMM2(7)
      COMMON /CTFAIO/  OC,CTFAI1(3),NUMERO
C
C - - FORMATS
C
 1000 FORMAT (/'  SENSA ALTRA PRECISION :'/'  NOMBRE MINIMOM DE LAS ITER
     .ACIONS :',I8/'  NOMBRE MAXIMOM DE LAS ITERACIONS :',I8)
 1001 FORMAT (/'  SANS AUTRE PRECISION :'/'  NOMBRE MINIMUM DES ITERATIO
     .NS :',I8/'  NOMBRE MAXIMUM DES ITERATIONS :',I8)
C
      IW    = IINFO ('I')
C
C - - QUESTIONS E EXPLICAS
C
      CALL QUEXGA
C
      NUMERO = 1
      CALL RESPON (ETURES)
C
      SOMEGA = 1.
      IF (.NOT.AITKEN)  THEN
         NUMERO = 2
         CALL LEGREA (SOMEGA)
      END IF
      OMEGA  = DBLE (SOMEGA)
      SEPS   = .5E-05
      IF (.NOT.ETURES)  THEN
         NUMERO = 3
         CALL RESPON (ALQUAI)
      ELSE
         ALQUAI = .FALSE.
      END IF
      IF (.NOT.ALQUAI)  THEN
         NUMERO = 4
         CALL LEGREA (SEPS)
      END IF
      EPS    = DBLE (SEPS)
      IF (IRESOL.LT.3)  THEN
         MINITR = 1
         IF (NOE.GE.4)  MINITR = NOE/2
         MAXITR = 3*NOE
      ELSE
         MINITR = 2*NBNC
         MAXITR = 3*NOE
         IF (CDUNS)  MAXITR = 2*MAXITR
      END IF
      ASSIGN 1001 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      WRITE (IW,IFORM)  MINITR,MAXITR
      NUMERO = 5
      CALL RESPON (ALQUAI)
      IF (.NOT.ALQUAI)  THEN
         NUMERO = 6
         CALL LEGENT (MINITR)
         NUMERO = 7
         CALL LEGENT (MAXITR)
      END IF
C
C - - COMPLEMENT PER GAUSS-SEIDEL
C
      CALL QUEXHA
C
      IF (IRESOL.GE.1 .AND. IRESOL.LE.3)  THEN
         IF (AITKEN)  THEN
            IF (SOMEGA.LT.0.)  SOMEGA = -SOMEGA
            NUMERO = 1
            CALL LEGENT (NBIRON)
            NUMERO = 2
            CALL LEGENT (ITPLUS)
         END IF
         IF (SOMEGA.LT.0.)  THEN
            NUMERO = 3
            GSSUR = .TRUE.
            CALL LEGENT (ISR)
            NUMERO = 4
            CALL LEGREA (SOMEG1)
            OMEGA1 = DBLE (SOMEG1)
            NUMERO = 5
            CALL LEGREA (SOMEG2)
            OMEGA2 = DBLE (SOMEG2)
         END IF
      END IF
C
      END
