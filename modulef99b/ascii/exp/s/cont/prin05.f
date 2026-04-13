      SUBROUTINE PRIN05 (IRESOL,IMPCON,LINDIC,INDIC)
C
C***********************************************************************
C     BUT : ESCRIURE LAS DONADAS DE GYPT05.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL          AITKEN,CDFROT,CDUNIL,CDUNS,CONDNS,ETURES,GSSUR,
     .                 IMPCON,LEMKE,OC
      INTEGER          INDIC(*)
      DOUBLE PRECISION EPS,OMEGA,OMEGA1,OMEGA2
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CDUNIL,CDFROT,CTFLO2(2),CONDNS,
     .                 GSSUR,LEMKE,AITKEN,CTFLO3(4)
      COMMON /CTFRES/  CTFRE1(4),MAXITR,MINITR,ISR,NBIRON,OMEGA,OMEGA1,
     .                 OMEGA2,CTFRE2(2),EPS,CTFRE3(3)
      COMMON /CTFINT/  CTFIN1(9),ETURES,CTFIN2
      COMMON /CTFMMG/  CTFMM1(3),ITPLUS,CTFMM2(7)
      COMMON /CTFAIO/  OC,CTFAI1,NFDATA,CTFAI2(2)
C
      WRITE (NFDATA,'(5X,''$ *** OPTIONS DE LA RESOLUTION :'')')
      WRITE (NFDATA,'(I15,10X,''$ IRESOL, METHODE DE RESOLUTION :'')')
     .                            IRESOL
      IF (IRESOL.EQ.0)  THEN
         WRITE (NFDATA,'(25X,''$ METHODE DIRECTE L*D*(TRANSPOSE L)'')')
      ELSE IF (IRESOL.EQ.1)  THEN
         WRITE (NFDATA,'(25X,''$ METHODE GAUSS-SEIDEL SURRELAXEE'')')
      ELSE IF (IRESOL.EQ.2)  THEN
         WRITE (NFDATA,'(25X,''$ METHODE GAUSS-SEIDEL SURRELAXEE ACCELER
     .EE'')')
      ELSE IF (IRESOL.EQ.3)  THEN
         WRITE (NFDATA,'(25X,''$ METHODE GAUSS-SEIDEL SURRELAXEE CONDENS
     .EE'')')
         IF (AITKEN)  THEN
            WRITE (NFDATA,'(L15,10X,''$ AVEC ACCELERATION DE CONVERGENCE
     .'')')                 AITKEN
         ELSE
            WRITE (NFDATA,'(L15,10X,''$ SANS ACCELERATION DE CONVERGENCE
     .'')')                 AITKEN
         END IF
      ELSE IF (IRESOL.EQ.4)  THEN
         WRITE (NFDATA,'(25X,''$ METHODE DE PROGRAMMATION LINEAIRE DE LE
     .MKE'')')
      ELSE IF (IRESOL.EQ.5)  THEN
         WRITE (NFDATA,'(25X,''$ METHODE DU GRADIENT CONJUGUE PRECONDITI
     .ONNE'')')
      END IF
C
      IF (LEMKE)  THEN
         IF (CDUNS .OR. .NOT.CDFROT)  THEN
            WRITE (NFDATA,'(E15.5,10X,''$ MAJORATION LAMBDA DES U TANGEN
     .TIELS'')')                  REAL (EPS)
         END IF
      ELSE IF (IRESOL.GT.0 .AND. IRESOL.LE.3)  THEN
         IF (ETURES)  THEN
            WRITE (NFDATA,'(L15,10X, ''$ TEST DE CONVERGENCE SUR RESIDUS
     .'')')                       ETURES
         ELSE
            WRITE (NFDATA,'(L15,10X,''$ TEST DE CONVERGENCE SUR VARIATIO
     .N RELATIVE'')')             ETURES
         END IF
         WRITE (NFDATA,'(E15.5,10X,''$ OMEGA, COEFFICIENT DE SURRELAXATI
     .ON'')')                     REAL (OMEGA)
         WRITE (NFDATA,'(E15.5,10X, ''$ EPSILON CONVERGENCE GAUSS-SEIDEL
     .'')')                       REAL (EPS)
         IF (AITKEN)  THEN
            WRITE (NFDATA,'(I15,10X,''$ 1 ACCELERATION AITKEN TTES LES N
     .BIRON ITERAT.'')')  NBIRON
            WRITE (NFDATA,'(I15,10X,''$ ITPLUS, NBRE D''''ITERATIONS G.-
     .S. TERMINALES'')')  ITPLUS
         END IF
         WRITE (NFDATA,'(I15,10X,''$ MINITR, NBRE MIN D''''ITERATIONS''/
     .I15,10X,''$ MAXITR, NBRE MAX D''''ITERATIONS'')')
     .                            MINITR,MAXITR
         IF (GSSUR)  THEN
            WRITE (NFDATA,'(20X,''$ RECHERCHE DE OMEGA OPTIMUM :'')')
            WRITE (NFDATA,'(I15,10X,''$ ISR, NOMBRE DE VALEURS DE TEST''
     .)')                         ISR
            WRITE (NFDATA,'(E15.5,10X,''$ OMEGA1, OMEGA MINIMUM'')')
     .                            REAL (OMEGA1)
            WRITE (NFDATA,'(E15.5,10X,''$ OMEGA2, OMEGA MAXIMUM'')')
     .                            REAL (OMEGA2)
         END IF
      ELSE IF (IRESOL.EQ.5)  THEN
         CALL PRIN15
      END IF
C
      IF (.NOT.IMPCON)  THEN
         WRITE (NFDATA,'(L15,10X,''$ IMPRESSION CONTRAINTES ELEM. PAR DE
     .FAUT'')')                   IMPCON
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ CHOIX IMPRESSION DE CONTRAINTES ELE
     .M.''/I15,10X,''$ NOMBRE D''''ELEMENTS CHOISIS  (0 --> TOUS)'')')
     .                            IMPCON,LINDIC
         IF (LINDIC.GT.0)  THEN
            WRITE (NFDATA,'(20X,''$ NUMEROS DES ELEMENTS CHOISIS :''/(I1
     .5,12I5))')                  (INDIC(I),I=1,LINDIC)
         END IF
      END IF
C
      END
