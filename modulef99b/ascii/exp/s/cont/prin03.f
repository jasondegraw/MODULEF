      SUBROUTINE PRIN03 (NUMA,E,NU)
C
C***********************************************************************
C     BUT : ESCRIURE L'IPOTESI ELASTICA RETENGUDA
C           E LAS CARACTERISTICAS FISICAS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL         AXISYM,OC,PROF
      INTEGER         NUMA(NMAT)
      REAL            E(NMAT),NU(NMAT)
      COMMON /CTFLOG/ PROF,AXISYM,CTFLO1(13)
      COMMON /CTFINT/ CTFIN1,NMAT,NOPTIO,CTFIN2(8)
      COMMON /CTFAIO/ OC,CTFAI1,NFDATA,CTFAI2(2)
C
      WRITE (NFDATA,'(5X,''$ *** CARACTERISTIQUES PHYSIQUES :'')')
      IF (.NOT.AXISYM)  THEN
         IF (NOPTIO.EQ.1)  THEN
            WRITE (NFDATA,'(I15,10X,''$ OPTION ELASTICITE : CONTRAINTES 
     .- PLANES'')')                 NOPTIO
         ELSE IF (NOPTIO.EQ.2)  THEN
            WRITE (NFDATA,'(I15,10X,''$ OPTION ELASTICITE : DEFORMATIONS
     . PLANES'')')                NOPTIO
         END IF
      ELSE
         WRITE (NFDATA,'(25X,''$ OPTION ELASTICITE : SYMETRIE DE REVOLUT
     .ION'')')
      END IF
C
      DO 1 I=1,NMAT
      WRITE (NFDATA,'(E15.5,10X,''$         MODULE D''''YOUNG MATERIAU''
     .,I3)')                      E (I),NUMA(I)
      WRITE (NFDATA,'(E15.5,10X,''$ COEFFICIENT DE POISSON MATERIAU'',I3
     .)')                         NU(I),NUMA(I)
    1 CONTINUE
C
      IF (PROF)  THEN
         WRITE (NFDATA,'(L15,10X,''$ ASSEMBLAGE PROFIL DE LA MATRICE'')'
     .)                           PROF
      ELSE
         WRITE (NFDATA,'(L15,10X,''$ ASSEMBLAGE  MORSE DE LA MATRICE'')'
     .)                           PROF
      END IF
C
      END
