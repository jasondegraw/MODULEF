      SUBROUTINE PRIN02 (CIFR,NUREF,NISO,TRIGOG,TVCU,NBGROU,NBNOD,
     .                   TVCUL,NZNONF,XMU,NBNFR,G)
C
C***********************************************************************
C     BUT : ESCRIURE LO CONTACTE/FRETAMENT.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL         CDFROT,CDUNIL,MANQUE,COULOM,OC
      INTEGER         CIFR,NBGROU(*),NBNFR(*),NBNOD(NBZC,*),NISO(*),
     .                NUREF(*),NZNONF(*)
      REAL            G(*),TRIGOG(*),TVCU(*),TVCUL(NBZC,*),XMU(*)
      COMMON /CTFPAR/ CTFPA1(5),NBZC,NBZF,CTFPA3(8)
      COMMON /CTFLOG/ CTFLO1(3),CDUNIL,CDFROT,CTFLO2(10)
      COMMON /CTFINT/ CTFIN1(4),MANQUE,COULOM,CTFIN2(3),NBNDNR,NDIFF
      COMMON /CTFAIO/ OC,CTFAI1,NFDATA,CTFAI2(2)
C
      WRITE (NFDATA,'(5X,''$ *** DESCRIPTION DU CONTACT :'')')
      IF (CDUNIL)  THEN
         WRITE (NFDATA,'(L15,10X,''$ CDUNIL, EXISTENCE DU CONTACT'')')
     .                   CDUNIL
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ CDUNIL, PROBLEME SANS CONTACT'')')
     .                   CDUNIL
         RETURN
      END IF
C
      WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE REFERENCES DE CONTACT'')')
     .                NBZC
      WRITE (NFDATA,'(20X,''$ NUMEROS DE REFERENCE DE CONTACT :'')')
      WRITE (NFDATA,'(I15,13I5/(I15,13I5))')
     .               (NUREF(I),I=1,NBZC)
C
      IF (MANQUE)  THEN
         WRITE (NFDATA,'(L15,10X,''$ DEFINITION DE NOEUDS DE CONTACT ISO
     .LES'')')           MANQUE
         WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE NOEUDS DE CONTACT DECRITS
     . ISOLEMENT'')')    NBNDNR
         DO 1 I=1,NBNDNR
         WRITE (NFDATA,'(I15,10X,''$ NUMERO DU NOEUD'',I3)')
     .                   NISO(I),I
    1    CONTINUE
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ SANS NOEUDS DE CONTACT ISOLES'')')
     .                   MANQUE
      END IF
C
      WRITE (NFDATA,'(20X,''$ VALEURS DES ANGLES (OX,N) PAR ZONES :'')')
      DO 2 I=1,NBZC
      WRITE (NFDATA,'(E15.5,10X,''$ ANGLE (OX,N) POUR LA REFERENCE'',I3)
     .')                    TRIGOG(I),NUREF(I)
    2 CONTINUE
C
      WRITE (NFDATA,'(20X,''$ VALEURS DES VCU LIMITES NORMALES PAR ZONES
     . :'')')
      NBZ = 0
      DO 3 I=1,NBZC
      WRITE (NFDATA,'(E15.5,10X,''$ LIMITE NORMALE POUR LA REFERENCE'',I
     .3)')                  TVCU(I),NUREF(I)
      IF (TVCU(I).GT.1.E14)  NBZ = NBZ + 1
    3 CONTINUE
*
      IF (NBZ.GT.0)  THEN
         WRITE (NFDATA,'(20X,''$ LIMITES DE DEPLACEMENT NORMAL - EN ESCA
     .LIER - :'')')
         NBR = 0
         DO 5 I=1,NBZC
         IF (TVCU(I).GE.1.E15)  THEN
            NBR  = NBR+1
            NBGR = NBGROU(NBR)
            WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE SOUS-ZONES POUR LA REF
     .ERENCE'',I3)')            NBGR,NUREF(I)
            DO 4 J=1,NBGR
            WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE NOEUDS SOUS-ZONE'',I3)
     .')                        NBNOD(NBR,J),J
            WRITE (NFDATA,'(E15.5,10X,''$ VCU LIMITE SOUS-ZONE'',I3)')
     .                          TVCUL(NBR,J),J
    4       CONTINUE
         END IF
    5    CONTINUE
      END IF
C
      WRITE (NFDATA,'(5X,''$ *** DESCRIPTION DU FROTTEMENT :'')')
      WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE REFERENCES DE FROTTEMENT'')'
     .)                    NBZF
      IF (.NOT.CDFROT)  RETURN
      IF (NBZF.LT.NBZC)  THEN
         WRITE (NFDATA,'(20X,''$ NUMEROS DE REFERENCE DE CONTACT SANS FR
     .OTTEMENT :'')')
         WRITE (NFDATA,'(I15,13I5/(I15,13I5))')
     .                         (NZNONF(I),I=1,NDIFF)
      END IF
      WRITE (NFDATA,'(20X,''$ COEFFICIENTS DE FROTTEMENT :'')')
      DO 6 I=1,NBZF
      WRITE (NFDATA,'(E15.5,10X,''$ COEFFICIENT DE FROTTEMENT POUR LA RE
     .FERENCE'',I3)')  XMU(I),NUREF(I)
    6 CONTINUE
C
      IF (CIFR.GT.0)  THEN
         WRITE (NFDATA,'(I15,10X,''$ CIFR, LOI DE FROTTEMENT : TRESCA'')
     .')                 CIFR
*
         NUMTOT = 0
         DO 7 I=1,NBZF
    7    NUMTOT = NUMTOT+NBNFR(I)
         WRITE (NFDATA,'(I15,10X,''$ NOMBRE DES SEUILS DE GLISSEMENT INI
     .TIAUX'')')         NUMTOT
         WRITE (NFDATA,'(20X,''$ SEUILS DE GLISSEMENT''/20X,''$ RANGES P
     .AR ORDRE CROISSANT NUMEROTATION DES NOEUDS :'')')
         WRITE (NFDATA,'(5E14.5/(5E14.5))')  (G(I),I=1,NUMTOT)
      ELSE
         WRITE (NFDATA,'(I15,10X,''$ CIFR, LOI DE FROTTEMENT : COULOMB''
     .)')                CIFR
      END IF
C
      END
