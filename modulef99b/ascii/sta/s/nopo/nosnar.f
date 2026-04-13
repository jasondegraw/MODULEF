      SUBROUTINE NOSNAR(NARET,NPOIN,N1,N2,NUM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DONNER DANS LE TABLEAU NARET LE NUMERO NUM DE L'ARETE DE
C  ---   SOMMETS N1,N2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.PISTRE            INRIA          10/06/83
C  ...................................................................
      DIMENSION NARET(2,*),NPOIN(*)
      COMMON/UNITES/LECTEU,IMPRIM,IFI(30)
 1000 FORMAT(' %% ERREUR NOSNAR : ARETE INCONNUE : ',3I6)
      IF (N1 .LT. N2) THEN
             NS1   = N1
             NS2   = N2
             ISIGN = 1
                      ELSE
             NS1   = N2
             NS2   = N1
             ISIGN = -1
      END IF
      IA  = NPOIN(NS1)
   10 CONTINUE
      IF (NS2 .NE. IABS(NARET(2,IA))) GO TO 20
      NUM = ISIGN * IA
      RETURN
   20 CONTINUE
      IA = NARET(1,IA)
      IF (IA .GT. 0) GO TO 10
      WRITE(IMPRIM,1000) IA,N1,N2
      STOP
      END
