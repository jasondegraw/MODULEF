      SUBROUTINE PRINT0 (G)
C
C=======================================================================
C     BUT : IMPRESSIONS POUR LA RESOLUTION GAUSS-SEIDEL ACCELEREE :
C           IMPRESSIONS INITIALES.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR,ETURES
      DOUBLE PRECISION G(*)
      COMMON /CTFPAR/  CTFPA1(8),NBNF,CTFPA2(6)
      COMMON /CTFLOG/  CTFLO1(5),ACTGFR,CTFLO2(9)
      COMMON /CTFROT/  ITFR,EPSFR,CTFRO1(8)
      COMMON /CTFINT/  CTFIN1(9),ETURES,CTFIN2
C
      IMPRI  = IINFO ('BAVARD')
      IW     = IINFO ('I')
      WRITE (IW,'(///10X,''------ RESULTATS DES ITERATIONS ----''/)')
      IF (IMPRI.GE.6)  THEN
         IF (.NOT.ETURES)  THEN
            WRITE (IW,'(10X,''ITERATION      VALEUR DU TEST''/13X,''NUME
     .RO'',6X,''DE CONVERGENCE'')')
         ELSE
            WRITE (IW,'(10X,''ITERATION      VALEUR MOYENNE''/13X,''NUME
     .RO'',11X,''DU RESIDU'')')
         END IF
         IF (ACTGFR)  THEN
            WRITE (IW,'(/10X,''*** INITIALISATION '',I3/10X,''EPSILON FR
     .OTTEMENT ='',E15.6))')  ITFR,EPSFR
            INDIC = 0
            DO 1 I=1,NBNF
            IF (DABS (G(I)).GT.0.D0)  INDIC = 1
    1       CONTINUE
            IF (INDIC.EQ.1)  THEN
               WRITE (IW,'(10X,''SEUILS DE GLISSEMENT INITIAUX :''/(8E15
     ..6))')   (SNGL (G(I)),I=1,NBNF)
            END IF
         END IF
      END IF
C
      END
