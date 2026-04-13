      SUBROUTINE PRINT4 (IDNF,G)
C
C=======================================================================
C     BUT : IMPRESSIONS POUR LA RESOLUTION ITERATIVE :
C           SEUILS DE GLISSEMENT A LA SOLUTION.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          CDFROT
      INTEGER          IDNF(2,*)
      DOUBLE PRECISION G(*)
      COMMON /CTFPAR/  CTFPA1(8),NBNF,CTFPA2(6)
      COMMON /CTFLOG/  CTFLO1(4),CDFROT,CTFLO2(10)
C
      IW     = IINFO ('I')
      IF (CDFROT)  THEN
         WRITE (IW,'(//10X,''------ SEUILS DE GLISSEMENT A LA SOLUTION -
     .-----''/(3(I6,E14.6,I6,E14.6)))')
     .         (2*IDNF(1,I),SNGL (G(I)),I=1,NBNF)
         WRITE (IW,'(/10X,''--------------------------------------------
     .----'')')
      END IF
C
      END
