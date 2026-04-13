      SUBROUTINE IMRESI (M,NTYP,RES,ITRAV,RTRAV)
C
C***********************************************************************
C     BUT : IMPRESSIONS TERMINALES POUR GAUSS-SEIDEL.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, NOVEMBRE 1991                :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR,CDFROT,CDUNIL,LEMKE
      INTEGER          ITRAV(*),M(*),NTYP(NTDL,2)
      REAL             RTRAV(*)
      DOUBLE PRECISION RES(NTDL),RESMAX,SUM,S1
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFRES/  CTFRE1,ITERAT,IREACT,CTFRE2(11),SUM,CTFRE3(5)
      COMMON /CTFLOG/  CTFLO1(3),CDUNIL,CDFROT,ACTGFR,CTFLO2(3),LEMKE,
     .                 CTFLO3(5)
      COMMON /CTFINT/  CTFIN1(4),S1,CTFIN2(5)
C
 1000 FORMAT (I18,1X,A10,E14.6)
C
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.LE.0)  RETURN
      IW    = IINFO ('I')
C
      IF (.NOT.LEMKE)  THEN
         WRITE (IW,'(//10X,''NOMBRE D''''ITERATIONS      :'',I15/10X,''V
     .ALEUR MOYENNE DU RESIDU :'',D15.7/10X,''TEST DE CONVERGENCE S1   :
     .'',D15.7/10X,36(1H-))')   ITERAT,SUM,S1
         IF (ACTGFR)  WRITE (IW,'(10X,''NOMBRE DE REACTUALISATIONS DES S
     .EUILS DE GLISSEMENT :'',I10)')  IREACT
      END IF
C
      IF (IMPRE.GT.6)  THEN
         IF (IMPRE.GT.10)  THEN
            WRITE (IW,'(//10X,''------ VECTEUR RESIDU --------------''//
     .(3(I7,E14.6,I5,E14.6)))')   (I,SNGL (RES(I)),I=1,NTDL)
            WRITE (IW,'(/10X,''------------------------------------'')')
         END IF
         RESMAX = 0.D0
         DO 1 I=1,NTDL
         IF (DABS (RES(I)).GT.RESMAX)  THEN
            RESMAX = DABS (RES(I))
            JEQ    = I
         END IF
    1    CONTINUE
         RESMAX = RESMAX*1.D-04
         WRITE (IW,'(//10X,''------ VECTEUR RESIDU ANALYSE ------''/)')
         NBEQUA = 0
         DO 2 I=1,NTDL
         IF (NTYP(I,1).LT.0)  THEN
            NBEQUA = NBEQUA + 1
            ITRAV(NBEQUA) = I
            RTRAV(NBEQUA) = SNGL (RES(I))
         END IF
    2    CONTINUE
         IF (NBEQUA.GT.0)  THEN
            WRITE (IW,'(/10X,''--> EQUATIONS BLOQUEES :''/(3(I7,E14.6,I5
     .,E14.6)))')   (ITRAV(I),RTRAV(I),I=1,NBEQUA)
         END IF
         IF (CDUNIL)  THEN
            NBEQUA = 0
            DO 3 I=1,NTDL
            IF (NTYP(I,1).GE.2)  THEN
               NBEQUA = NBEQUA + 1
               ITRAV(NBEQUA) = I
               RTRAV(NBEQUA) = SNGL (RES(I))
            END IF
    3       CONTINUE
            IF (NBEQUA.GT.0)  THEN
               IF (CDFROT)  THEN
                  WRITE (IW,'(/10X,''--> EQUATIONS DE CONTACT ET FROTTEM
     .ENT :''/(3(I7,E14.6,I5,E14.6)))')   (ITRAV(I),RTRAV(I),I=1,NBEQUA)
               ELSE
                  WRITE (IW,'(/10X,''--> EQUATIONS DE CONTACT :''/(3(I7,
     .E14.6,I5,E14.6)))')   (ITRAV(I),RTRAV(I),I=1,NBEQUA)
               END IF
            END IF
         END IF
         NBEQUA = 0
         RMOYEN = 0.
         DO 4 I=1,NTDL
         IF (NTYP(I,1).EQ.0 .OR. NTYP(I,1).EQ.1)  THEN
            IF (DABS (RES(I)).GT.RESMAX)  THEN
               NBEQUA = NBEQUA + 1
               RMOYEN = RMOYEN + SNGL (RES(I))
            END IF
         END IF
    4    CONTINUE
         IF (NBEQUA.GT.0)  THEN
            WRITE (IW,'(/10X,''--> EQUATIONS COURANTES :'')')
            RMOYEN = RMOYEN/FLOAT (NBEQUA)
            WRITE (IW,'(10X,''VALEUR MAXIMUM DU RESIDU :'',E15.5,''    (
     .EQUATION'',I7,'')''/10X,''NOMBRE D''''EQUATIONS A RESIDU SUPERIEUR
     . A'',E15.6,'' :'',I6/10X,''VALEUR MOYENNE DES RESIDUS DE CES EQUAT
     .IONS :'',E17.6)')  SNGL (1.D+04*RESMAX),JEQ,RESMAX,NBEQUA,RMOYEN
         END IF
         WRITE (IW,'(/10X,''------------------------------------'')')
      END IF
C
      END
