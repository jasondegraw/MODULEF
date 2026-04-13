      SUBROUTINE PRIN04 (NUREFC,LOXN,DF,NUNODL,VALDL)
C
C***********************************************************************
C     BUT : ESCRIURE LOS CARGAMENTS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL         CHFRON,FORIMP,LOXN(*),OC
      INTEGER         NUNODL(*),NUREFC(*)
      REAL            DF(2,*),VALDL(*)
      COMMON /CTFINT/ CTFIN1(5),CHFRON,CTFIN2(2),NBFRON,CTFIN3(2)
      COMMON /CTFMMG/ CTFMM1(6),FORIMP,CTFMM2(3),NBDELI
      COMMON /CTFAIO/ OC,CTFAI1,NFDATA,CTFAI2(2)
C
      WRITE (NFDATA,'(5X,''$ *** CHARGEMENTS SURFACIQUES :'')')
      IF (CHFRON)  THEN
         WRITE (NFDATA,'(L15,10X,''$ EXISTENCE DE DENSITES SURFACIQUES D
     .E FORCES'')')  CHFRON
         WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE REFERENCES DE CHARGEMENTS
     .'')')    NBFRON
C
         WRITE (NFDATA,'(20X,''$ NUMEROS DE REFERENCE DES CHARGEMENTS SU
     .RFACIQUES :''/(I15,12I5))')  (NUREFC(I),I=1,NBFRON)
         DO 1 I=1,NBFRON
         WRITE (NFDATA,'(L15,10X,''$ DENSITE DE FORCE (X,Y) SI .TRUE., S
     .INON (N,T),''/25X,''$ POUR LA REFERENCE'',I3)')  LOXN(I),NUREFC(I)
         IF (LOXN(I))  THEN
            WRITE (NFDATA,'(E15.5,10X,''$ DENSITE EN X,'')')  DF(1,I)
            WRITE (NFDATA,'(E15.5,10X,''$ DENSITE EN Y'')')   DF(2,I)
         ELSE
            WRITE (NFDATA,'(E15.5,10X,''$ DENSITE NORMALE,'')')  DF(1,I)
            WRITE (NFDATA,'(E15.5,10X,''$ DENSITE TANGENTIELLE'')')
     .                                DF(2,I)
         END IF
    1    CONTINUE
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ SANS DENSITES SURFACIQUES DE FORCES
     .'')')            CHFRON
      END IF
C
      IF (FORIMP)  THEN
         WRITE (NFDATA,'(L15,10X,''$ EXISTENCE DE FORCES SURFACIQUES NOD
     .ALES'')')       FORIMP
         WRITE (NFDATA,'(I15,10X,''$ NOMBRE D''''EQUATIONS A FORCES IMPO
     .SEES'')')    NBDELI
         IF (NBDELI.GT.0)  THEN
            DO 2 I=1,NBDELI
            WRITE (NFDATA,'(I15,10X,''$ NUMERO DE L''''EQUATION'',I3)')
     .             NUNODL(I),I
            WRITE (NFDATA,'(E15.6,10X,''$ FORCE IMPOSEE CORRESPONDANTE''
     .)')          VALDL(I)
    2       CONTINUE
         END IF
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ SANS FORCES SURFACIQUES NODALES'')'
     .)            FORIMP
      END IF
C
      WRITE (NFDATA,'(5X,''$ ********** DONNEES DETERMINEES PAR L''''UTI
     .LISATEUR POUR SMINIT :'')')
      WRITE (NFDATA,'(5X,''$ ********** FIN DES DONNEES DE L''''UTILISAT
     .EUR...'')')
C
      END
