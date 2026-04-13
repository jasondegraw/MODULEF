      SUBROUTINE RESOLV (M)
C
C***********************************************************************
C     BUT : RESOLUTION D'UN PROBLEME DE CONTACT/FROTTEMENT :
C           RESOLUTION DU SYSTEME LINEAIRE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*80    CTITRE
      LOGICAL         AITKEN,CONDNS,LEMKE
      INTEGER         M(*)
      COMMON /CTFLOG/ CTFLO1(7),CONDNS,CTFLO2,LEMKE,AITKEN,CTFLO3(4)
C
      IMPRE  = IINFO ('BAVARD')
      IMPRIM = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1X, 72(''&'')/'' RESOLV : SOLVEUR
     .''///)')
C
C - - CHOIX DE LA METHODE DE RESOLUTION :
C - -       IRESOL = 0 : METHODE DIRECTE (PROBLEME SANS CONTACT),
C - -       IRESOL = 1 : METHODE DE GAUSS-SEIDEL SURRELAXEE,
C - -       IRESOL = 2 : METHODE DE G.-S. SURRELAXEE ACCELEREE AITKEN,
C - -       IRESOL = 3 : METHODE DE G.-S. SURRELAXEE AVEC CONDENSATION,
C - -       IRESOL = 4 : METHODE DE PIVOTAGE DE LEMKE,
C - -       IRESOL = 5 : METHODE DU GRADIENT CONJUGUE.
C
      CALL LIBENT (IRESOL)
*
      IF (IRESOL.GT.0)  THEN
        IF (IRESOL.EQ.2)  THEN
           AITKEN = .TRUE.
        ELSE IF (IRESOL.EQ.3)  THEN
           CONDNS = .TRUE.
           CALL LIBLOG (AITKEN)
        ELSE IF (IRESOL.EQ.4)  THEN
           CONDNS = .TRUE.
           LEMKE  = .TRUE.
        END IF
      END IF

C
C - - INITIALISATIONS
C
      CALL RESINI (M)
C
C - - APPEL DU SOLVEUR
C
      IF (CONDNS)  THEN
         IF (LEMKE)  THEN
            CALL RLEMKE (M)
         ELSE
            CALL RESOLC (M)
         END IF
      ELSE IF (AITKEN)  THEN
         CALL RESOLA (M)
      ELSE IF (IRESOL.EQ.1)  THEN
         CALL RESOLG (M)
      ELSE IF (IRESOL.EQ.5)  THEN
         CALL RESOGC (M)
      ELSE
         CALL RESOLD (M)
      END IF
C
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(//'' FIN DU MODULE RESOLV''/1X,72
     .(''&'')/)')
C
      END
