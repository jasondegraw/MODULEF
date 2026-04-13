      SUBROUTINE RES2GC (IRESOL)
C
C***********************************************************************
C     BUT : DONADAS DE LOS PARAMETRES DE LA RESOLUCION LEMKE O
C           GRADIENT CONJUGAT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      LOGICAL          ALQUAI,CDFROT,CDUNS,LEMKE,OC
      DOUBLE PRECISION EPS,EPSILN,ECNVPA,AMULT,AMULT1,AMULT2
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2,CDFROT,CTFLO3(4),LEMKE,
     .                 CTFLO4(5)
      COMMON /CTFRES/  CTFRE1(4),MAXITR,MINITR,ECNVPA,AMULT,AMULT1,
     .                 AMULT2,CTFRE2(2),EPS,EPSILN,CTFRE3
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
      IMPRE = IINFO ('BAVARD')
C
C - - QUESTIONS E EXPLICAS
C
      CALL QUEXGB
C
      IF (LEMKE)  THEN
         IF (CDUNS .OR. .NOT.CDFROT)  THEN
            NUMERO = 1
            CALL LEGREA (SEPS)
            EPS = DBLE (SEPS)
         END IF
      ELSE IF (IRESOL.EQ.5)  THEN
         SEPS   = .5E-05
         NUMERO = 2
         CALL RESPON (ALQUAI)
         IF (.NOT.ALQUAI)  THEN
            NUMERO = 3
            CALL LEGREA (SEPS)
         END IF
         EPS    = DBLE (SEPS)
         MINITR = MAX0 (NTDL/20,1)
         MAXITR = NTDL
         ASSIGN 1001 TO IFORM
         IF (OC)  ASSIGN 1000 TO IFORM
         WRITE (IW,IFORM)  MINITR,MAXITR
         NUMERO = 4
         CALL RESPON (ALQUAI)
         IF (.NOT.ALQUAI)  THEN
            NUMERO = 5
            CALL LEGENT (MINITR)
            NUMERO = 6
            CALL LEGENT (MAXITR)
         END IF
C
         CALL QUEXHB
         NUMERO = 1
         CALL RESPON (ALQUAI)
         IF (.NOT.ALQUAI)  THEN
            NUMERO = 2
            CALL LEGREA (SEPSIL)
            EPSILN = DBLE (SEPSIL)
            NUMERO = 3
            CALL LEGREA (SECVPA)
            ECNVPA = DBLE (SECVPA)
            NUMERO = 4
            CALL LEGREA (SAMULT)
            AMULT  = DBLE (SAMULT)
            IF (SAMULT.LT.0.)  THEN
               NUMERO = 5
               CALL LEGREA (SAMUL1)
               AMULT1 = DBLE (SAMUL1)
               NUMERO = 6
               CALL LEGREA (SAMUL2)
               AMULT2 = DBLE (SAMUL2)
            END IF
         ELSE
            EPSILN = 1.D-07
            ECNVPA = .5D-03
            AMULT  = 1.D+00
            AMULT1 = 0.D+00
            AMULT2 = 0.D+00
         END IF
      END IF
C
      END
