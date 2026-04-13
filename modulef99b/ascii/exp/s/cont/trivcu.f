      SUBROUTINE TRIVCU (M)
C
C=======================================================================
C     BUT : ACQUISITION DES DONNEES COMPLEMENTAIRES POUR LE CONTACT :
C           ANGLES (OX,N), AINSI QUE LIMITES VCU ADMISES POUR LES
C           DEPLACEMENTS NORMAUX, PAR ZONES.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      INTEGER         M(*)
      COMMON /CTFPAR/ CTFPA1,NOE,CTFPA2(3),NBZC,CTFPA3(9)
C
      CALL READRE (2,'*RTG',IARTRG,NBZC,M,NSS)
      CALL LECANG (M(IARTRG))
C
      CALL READRE (2,'*VCU',IATVCU,NBZC,M,NSS)
      CALL LECTVC (M(IATVCU),NBSSZ)
      IF (NBSSZ.GT.0)  THEN
         CALL READRE (1,'*NGR',IANBGR,NBZC    ,M,NSS)
         CALL READRE (1,'*NBN',IANBND,NBZC*NOE,M,NSS)
         CALL READRE (1,'*VCL',IAVCUL,NBZC*NOE,M,NSS)
         CALL LECSGR (M(IATVCU),M(IANBGR),M(IANBND),M(IAVCUL))
      END IF
C
      END
