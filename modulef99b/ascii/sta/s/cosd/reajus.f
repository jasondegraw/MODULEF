      SUBROUTINE REAJUS(NBREMO,NMMAS1,NMMAS2,NSTOC1,NSTOC2,NINDI1,
     +                  NINDI2,L1,L2,IPLONG)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  REAJUSTER LA TAILLE,LE NOMBRE D INDICES,LE CODE DE SYMETRIE
C  ---    DES TABLEAUX ELEMENTAIRES DE MASSE RESP(RAIDEUR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  --------------
C  NMMAS1,NMMAS2 : NOMBRE DE MOTS DES 2 TAB ELEMENTAIRES
C  NSTOC1,NSTOC2 : CODE DE SYMETRIE <0 NON SYM
C  NINDI1,NINDI2 : NOMBRE D INDICES
C  L1,L2 : PERMETTENT UN CHANGEMENT DE TYPE ( SORTIE )
C  IPLONG :  0 SI PAS DE TRANSFORMATION
C            1 MAT DIAGONALE DS SYMETRIQUE
C            2 MAT DIAGONALE DS MAT NON SYMETRIQUE
C            3 MAT NON SYMETRIQUE DS MAT SYMETRIQUE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :   MARINA VIDRASCU   INRIA JANVIER 1980
C  ...................................................................
      IF(NSTOC1.EQ.NSTOC2) RETURN
      IF (NSTOC1 .LT. 0 .AND. NSTOC2 .EQ. 0) THEN
C
C         ------   1:N.SYM   2:DIAG   ------
          L1     = NMMAS2/NBREMO
          NMMAS2 = L1*L1*NBREMO
          IPLONG = 2
      ELSE  IF (NSTOC1 .LT. 0 .AND. NSTOC2 .GT. 0) THEN
C
C         ------   1: N.SYM   2:SYM   ------
          L1     = NMMAS2/NBREMO
          L2     = INT(SQRT(1+8.*L1)*0.5)
          NMMAS2 = L2*L2*NBREMO
          IPLONG = 3
      ELSE  IF (NSTOC1 .EQ. 0 .AND. NSTOC2 .LT. 0) THEN
C
C         ------   1:DIAG   2:N.SYM   ------
          NMMAS1 = NMMAS1*NMMAS1/NBREMO
          NSTOC1 = NSTOC2
          IPLONG = 0
          NINDI1 = 2
      ELSE  IF (NSTOC1 .EQ. 0 .AND. NSTOC2 .GT. 0) THEN
C
C         ------   1:DIAG   2:SYM   ------
          NMMAS1 = NMMAS1*(NMMAS1/NBREMO+1)/2
          NSTOC1 = NSTOC2
          IPLONG = 0
      ELSE  IF (NSTOC1 .GT. 0 .AND. NSTOC2 .LT. 0) THEN
C
C         ------   1:SYM    2:NSYM   ------
          L2     = INT(0.5*SQRT(1+8.*NMMAS1/NBREMO))
          NMMAS1 = L2*L2*NBREMO
          NSTOC1 = NSTOC2
          NINDI1 = 2
          IPLONG = 0
      ELSE  IF (NSTOC1 .GT. 0 .AND. NSTOC2 .EQ. 0) THEN
C
C         ------   1:SYM    2:DIAG   ------
          L1     = NMMAS2/NBREMO
          NMMAS2 = L1*(L1+1)*NBREMO/2
          IPLONG = 1
      END IF
      RETURN
      END
