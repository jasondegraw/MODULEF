      SUBROUTINE HPAS (COOR,IDNC,TRIGOG,NBNZA,PAS)
C
C***********************************************************************
C     BUT : CALCUL DU PAS DU MAILLAGE POUR CHACUNE DES ZONES DE CONTACT.
C           LIMITATIONS :
C           - CHAQUE ZONE DE FRONTIERE DOIT ETRE CONTINUE, NE PAS COM-
C             PORTER PAR EXEMPLE DES NOEUDS INTERNES SUPPORTANT DES
C             CONDITIONS AUX LIMITES,
C           - LE MAILLAGE DOIT ETRE DE PAS CONSTANT SUR CHAQUE ZONE,
C           - IL N'EST PAS PREVU D'ADMETTRE DES GRANDES DEFORMATIONS.
C
C           NORMALEMENT, CHAQUE ZONE DE CONTACT COMPORTE AU MOINS DEUX
C           NOEUDS. SI CETTE CONDITION N'EST PAS REMPLIE, IL EST NECES-
C           SAIRE QUE LES DIFFERENTES ZONES SOIENT CONTIGUES ET QUE SUR
C           LEUR ENSEMBLE LE PAS DU MAILLAGE SOIT TOUJOURS CONSTANT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, DECEMBRE 1989                :
C-----------------------------------------------------------------------
C
      LOGICAL          CDUNS
      INTEGER          DEB,FIN,IDNC(2,NBNC),NBNZA(2,NBZC),ZONE
      REAL             PAS(NBZC)
      DOUBLE PRECISION COOR(2,NOE),ANGDEG,ANGRAD,ABSANG,PI,
     .                 TRIGOG(4,NBZC),XBI
      COMMON /CTFPAR/  CTFPA1,NOE,CTFPA2(2),NBZCS,NBZC,CTFPA3,NBNC,
     .                 CTFPA4(7)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(12)
C
      PI=DACOS (-1.D0)
C
C - - CALCUL DU PAS POUR LES ZONES DE CONTACT VIS A VIS
C
      FIN = 0
      IF (CDUNS)  THEN
         IZONE = NBZCS+1
         DO 1 ZONE=1,NBZCS-1,2
         NBNDZ = NBNZA(1,ZONE)
         DEB   = FIN+1
         FIN   = FIN+NBNDZ
         NDD   = IDNC(1,DEB)
         IF (NBNDZ.GT.1)  THEN
            NDF = IDNC(1,FIN)
            XBI = DFLOAT (NBNDZ-1)
         ELSE
            IF (ZONE.LT.NBZC)  THEN
               NDF = IDNC(1,FIN+1)
            ELSE
               NDF = NDD
               NDD = IDNC(1,FIN-1)
            END IF
            XBI = 1.D0
         END IF
         ANGDEG = TRIGOG(1,ZONE)+90.D0
         ANGRAD = PI*ANGDEG/180.D0
         ABSANG = DABS (ANGDEG)
         IF (45.D0 .LE. ABSANG .AND. 135.D0 .GE. ABSANG)  THEN
            PAS(ZONE) = SNGL (DABS ((COOR(2,NDF)-COOR(2,NDD))/
     .                       (XBI*DSIN (ANGRAD))))
         ELSE
            PAS(ZONE) = SNGL (DABS ((COOR(1,NDF)-COOR(1,NDD))/
     .                       (XBI*DCOS (ANGRAD))))
         END IF
         PAS(ZONE  ) = ABS (PAS(ZONE))
         PAS(ZONE+1) = PAS(ZONE)
    1    CONTINUE
      ELSE
         IZONE = 1
      END IF
C
C - - CALCUL DU PAS DANS LE CAS GENERAL
C
      DO 2 ZONE=IZONE,NBZC
      NBNDZ = NBNZA(1,ZONE)
      DEB = FIN+1
      FIN = FIN+NBNDZ
      NDD = IDNC(1,DEB)
      IF (NBNDZ.GT.1)  THEN
         NDF = IDNC(1,FIN)
         XBI = DFLOAT (NBNDZ-1)
      ELSE
         IF (ZONE.LT.NBZC)  THEN
            NDF = IDNC(1,FIN+1)
         ELSE
            NDF = NDD
            NDD = IDNC(1,FIN-1)
         END IF
         XBI = 1.D0
      END IF
      ANGDEG = TRIGOG(1,ZONE)+90.D0
      ANGRAD = PI*ANGDEG/180.D0
      ABSANG = DABS (ANGDEG)
      IF (45.D0 .LE. ABSANG .AND. 135.D0 .GE. ABSANG)  THEN
         PAS(ZONE) = SNGL (DABS ((COOR(2,NDF)-COOR(2,NDD))/
     .                    (XBI*DSIN (ANGRAD))))
      ELSE
         PAS(ZONE) = SNGL (DABS ((COOR(1,NDF)-COOR(1,NDD))/
     .                    (XBI*DCOS (ANGRAD))))
      END IF
      PAS(ZONE) = ABS (PAS(ZONE))
    2 CONTINUE
C
      END
