      SUBROUTINE PRIN15
C
C***********************************************************************
C     BUT : ESCRIURE LAS DONADAS DE GYPT05 PER IRESOL = 5.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      LOGICAL          OC
      DOUBLE PRECISION AMULT,AMULT1,AMULT2,ECNVPA,EPS,EPSILN
      COMMON /CTFRES/  CTFRE1(4),MAXITR,MINITR,ECNVPA,AMULT,AMULT1,
     .                 AMULT2,CTFRE2(2),EPS,EPSILN,CTFRE3
      COMMON /CTFAIO/  OC,CTFAI1,NFDATA,CTFAI2(2)
C
      WRITE (NFDATA,'(E15.5,10X,''$ EPSILON DE CONVERGENCE'')')
     .                            REAL (EPS)
C
      WRITE (NFDATA,'(E15.5,10X,''$ EPSILON DE REGULARISATION'')')
     .                            REAL (EPSILN)
C
      WRITE (NFDATA,'(E15.5,10X,''$ EPSILON DE CONVERGENCE PARTIELLE'')'
     .)                           REAL (ECNVPA)
C
      WRITE (NFDATA,'(I15,10X,''$ MINITR, NBRE MIN D''''ITERATIONS''/I15
     .,10X,''$ MAXITR, NBRE MAX D''''ITERATIONS'')')
     .                            MINITR,MAXITR
C
      WRITE (NFDATA,'(E15.5,10X, ''$ PARAMETRE ALPHA DU PRECONDITIONNEUR
     .'')')                       REAL (AMULT)
      IF (AMULT.LT.0.D0)  THEN
         WRITE (NFDATA,'(E15.5,10X,''$ VALEUR MINIMUM DU PARAMETRE ALPHA
     .'')')                       REAL (AMULT1)
         WRITE (NFDATA,'(E15.5,10X,''$ VALEUR MAXIMUM DU PARAMETRE ALPHA
     .'')')                       REAL (AMULT2)
      END IF
C
      END
