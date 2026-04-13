      SUBROUTINE IMPCAR (IMAT,ORT)
C
C***********************************************************************
C     BUT : IMPRESSION DES CARACTERISTIQUES PHYSIQUES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JUILLET 1990                 :
C-----------------------------------------------------------------------
C
      CHARACTER*33    TXT
      LOGICAL         AXISYM
      INTEGER         IMAT(  NMAT)
      REAL            ORT (2,NMAT)
      COMMON /CTFPAR/ CTFPA1(12),NOPTIO,CTFPA2(2)
      COMMON /CTFLOG/ CTFLO1,AXISYM,CTFLO2(13)
      COMMON /CTFINT/ IBID1,NMAT,CTFIN1(9)
C
      IW    = IINFO ('I')
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.LE.0)  RETURN
C
      WRITE (IW,'(/8X,72(1H+)/8X,''* VALEURS INITIALES''//10X,''PROPRIET
     .ES CARACTERISTIQUES DES MATERIAUX :''/11X,''MATERIAU            E 
     .-            NU''/)')
*
      DO 1 J=1,NMAT
      WRITE (IW,'(I19,2E15.5)')  IMAT(J),(ORT(I,J),I=1,2)
    1 CONTINUE
C
      IF (.NOT.AXISYM)  THEN
         TXT = 'DEFORMATIONS PLANES'
         IF (NOPTIO.EQ.1)  TXT = 'CONTRAINTES PLANES'
      ELSE
         TXT = 'PROBLEME A SYMETRIE DE REVOLUTION'
      END IF
      WRITE (IW,'(/8X,72(1H+)/8X,''* LOI DE COMPORTEMENT : '',A)')  TXT
C
      END
