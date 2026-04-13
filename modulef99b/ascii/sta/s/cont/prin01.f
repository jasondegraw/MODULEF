      SUBROUTINE PRIN01 (NUMX,NUMY,NUREF,VBNNR,NUNOD,VBNNN)
C
C***********************************************************************
C     BUT : ESCRIURE LAS CONDICIONS ALS LIMITS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1990                 :
C-----------------------------------------------------------------------
C
      LOGICAL         CLIMNN,OC
      INTEGER         NUMX(*),NUMY(*),NUNOD(*),NUREF(*)
      REAL            VBNNR(2,*),VBNNN(2,*)
      COMMON /CTFPAR/ CTFPA1(11),VTG,CTFPA2(3)
      COMMON /CTFLOG/ CTFLO1(14),CLIMNN
      COMMON /CTFINT/ CTFIN1(9),NBCLRF,NBNDBL
      COMMON /CTFMMG/ CTFMM1(7),NBRFX,NBRFY,CTFMM2(2)
      COMMON /CTFAIO/ OC,CTFAI1,NFDATA,CTFAI2(2)
C
      WRITE (NFDATA,'(5X,''$ *** DESCRIPTION DES CONDITIONS AUX LIMITES 
     .- :'')')
      WRITE (NFDATA,'(I15,10X, ''$ NOMBRE DE REFERENCES DE BLOCAGES EN X
     .'')')           NBRFX
      WRITE (NFDATA,'(I15,10X, ''$ NOMBRE DE REFERENCES DE BLOCAGES EN Y
     .'')')           NBRFY
      IF (NBRFX.GT.0)  THEN
         WRITE (NFDATA,'(20X,''$ NUMEROS DE REFERENCE BLOQUES EN X :'')'
     .)
         WRITE (NFDATA,'(I15,13I5/(I15,13I5))')  (NUMX(I),I=1,NBRFX)
      END IF
      IF (NBRFY.GT.0)  THEN
         WRITE (NFDATA,'(20X,''$ NUMEROS DE REFERENCE BLOQUES EN Y :'')'
     .)
         WRITE (NFDATA,'(I15,13I5/(I15,13I5))')  (NUMY(I),I=1,NBRFY)
      END IF
C
      WRITE (NFDATA,'(E15.5,10X,''$ VTG : COEFFICIENT DE BLOCAGE'')')
     .                      VTG
      IF (CLIMNN)  THEN
         WRITE (NFDATA,'(L15,10X,''$ CLIMNN : DEPLACEMENTS IMPOSES/DEFIN
     .ITIONS ISOLEES'')')      CLIMNN
         WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE REFERENCES A DEPLACEMENT 
     .- IMPOSE'')')  NBCLRF
         IF (NBCLRF.GT.0)  THEN
            DO 5 I=1,NBCLRF
            WRITE (NFDATA,'(I15,10X,''$ NUMERO DE REFERENCE'')')
     .                      NUREF(I)
            IF (VBNNR(1,I).LT.1.E15)  WRITE (NFDATA,'(E15.5,10X,''$ DEPL
     .ACEMENT IMPOSE EN X'')')  VBNNR(1,I)
            IF (VBNNR(2,I).LT.1.E15)  WRITE (NFDATA,'(E15.5,10X,''$ DEPL
     .ACEMENT IMPOSE EN Y'')')  VBNNR(2,I)
    5       CONTINUE
         END IF
C
         WRITE (NFDATA,'(I15,10X,''$ NOMBRE DE D.-L. DECRITS ISOLEMENT''
     .)')       NBNDBL
         IF (NBNDBL.GT.0)  THEN
            DO 6 I=1,NBNDBL
            WRITE (NFDATA,'(I15,10X,''$ NUMERO DU NOEUD'')')  NUNOD(I)
            IF (VBNNN(1,I).LT.1.E15)  THEN
               IDL = 1
               WRITE (NFDATA,'(I15,10X,''$ NUMERO DU D.-L. BLOQUE'')')
     .                      IDL
               WRITE (NFDATA,'(E15.5,10X,''$ DEPLACEMENT IMPOSE EN X'')'
     .)                     VBNNN(1,I)
            ELSE
               IDL = 2
               WRITE (NFDATA,'(I15,10X,''$ NUMERO DU D.-L. BLOQUE'')')
     .                      IDL
               WRITE (NFDATA,'(E15.5,10X,''$ DEPLACEMENT IMPOSE EN Y'')'
     .)                     VBNNN(2,I)
            END IF
    6       CONTINUE
         END IF
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ CLIMNN : PAS DE DONNEES COMPLEMENTA
     .IRES'')')      CLIMNN
      END IF
C
      END
