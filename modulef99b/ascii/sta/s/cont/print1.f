      SUBROUTINE PRINT1 (RES)
C
C=======================================================================
C     BUT : IMPRESSIONS POUR LA RESOLUTION ITERATIVE :
C           SORTIE SANS CONVERGENCE.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR
      DOUBLE PRECISION OMEGA,RES(NTDL),S1
      COMMON /CTFPAR/  NTDL,CTFPA1(14)
      COMMON /CTFLOG/  CTFLO1(5),ACTGFR,CTFLO2(9)
      COMMON /CTFRES/  CTFRE1(2),IREACT,CTFRE2,MAXITR,MINITR,CTFRE3(2),
     .                 OMEGA,CTFRE4(11)
      COMMON /CTFINT/  CTFIN1(4),S1,CTFIN2(5)
C
      IMPRI  = IINFO ('BAVARD')
      IW     = IINFO ('I')
C
      WRITE (IW,'(//10X,''**** ATTENTION ****''/10X,''IL N''''Y A PAS EU
     . CONVERGENCE : L''''EXECUTION A ETE FORCEE''//10X,''OMEGA :'',E32.
     .7/10X,''NOMBRE MINIMUM D''''ITERATIONS :'',I10/10X,''NOMBRE MAXIMU
     .M D''''ITERATIONS :'',I10/10X,''TEST DE CONVERGENCE S1 :'',D16.7)'
     .)      REAL (OMEGA),MINITR,MAXITR,REAL (S1)
      IF (ACTGFR)  WRITE (IW,'(10X,''NOMBRE DE REACTUALISATIONS DES SEUI
     .LS DE GLISSEMENT :'',I10)')  IREACT
C
      IF (IMPRI.GE.10)  THEN
         WRITE (IW,'(//10X,''------ VECTEUR RESIDU --------------''//(3(
     .I7,E14.6,I5,E14.6)))')   (I,REAL (RES(I)),I=1,NTDL)
         WRITE (IW,'(/10X,''------------------------------------'')')
      END IF
C
      END
