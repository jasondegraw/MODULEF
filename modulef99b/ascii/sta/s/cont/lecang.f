      SUBROUTINE LECANG (RTRIG)
C
C=======================================================================
C     BUT : LECTURE DES ANGLES (OX,N) PAR ZONES DE CONTACT.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      REAL            RTRIG(NBZC)
      COMMON /CTFPAR/ CTFPA1(5),NBZC,CTFPA2(9)
C
      DO 1 I=1,NBZC
      CALL LIBRSP (RTRIG(I))
    1 CONTINUE
C
      END
