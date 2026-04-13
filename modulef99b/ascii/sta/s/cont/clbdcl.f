      SUBROUTINE CLBDCL (BDC3,BDC4)
C
C***********************************************************************
C     BUT : EVENTUEL RECLASSEMENT DES D.-L. DE NOEUDS POUR LESQUELS
C           LEUR DESCRIPTION AURAIT ETE FAITE A L'ENVERS.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER          BDC3(3,NB)
      DOUBLE PRECISION AUX,BDC4(NB)
      COMMON /CTFPAR/  CTFPA1(3),NB,CTFPA2(3),NBNC,CTFPA3(7)
C
      DO 1 I=1,NB-1
      J = I + 1
      IF (BDC3(2,J).EQ.BDC3(2,I))  THEN
         IF (BDC3(3,I).EQ.2)  THEN
            BDC3(3,I) = 1
            BDC3(3,J) = 2
            AUX       = BDC4(I)
            BDC4(I)   = BDC4(J)
            BDC4(J)   = AUX
         END IF
      END IF
    1 CONTINUE
C
      END
