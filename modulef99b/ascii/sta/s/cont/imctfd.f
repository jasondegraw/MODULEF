      SUBROUTINE IMCTFD (NOE,NTYP,IMPR)
C
C***********************************************************************
C     BUT : IMPRESSION DU TABLEAU CTFD DE LA S.D. CTFR.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER   NTYP(2*NOE,2)
C
      IF (IMPR.LE.6)  RETURN
      IMPRIM = IINFO ('I')
      WRITE (IMPRIM,'(/'' TABLEAU  C T F D''/1X,16(''-'')/''  CARACTERIS
     .ATION DES EQUATIONS''//)')
C
      DO 1 NOD=1,NOE
      IEQ2   = 2*NOD
      IEQ1   = IEQ2-1
      ICODE1 = NTYP(IEQ1,1)
      IF (ICODE1.EQ.-2)  THEN
         WRITE (IMPRIM,'('' NOEUD NO'',I6,''  EQUATION'',I6,''   BLOQUEE
     . EN CONDITION AUX LIMITES, DEPLACEMENT IMPOSE'')')  NOD,IEQ1
      ELSE IF (ICODE1.EQ.-1)  THEN
         WRITE (IMPRIM,'('' NOEUD NO'',I6,''  EQUATION'',I6,''   BLOQUEE
     . EN CONDITION AUX LIMITES'')')  NOD,IEQ1
      ELSE IF (ICODE1.EQ. 2)  THEN
         WRITE (IMPRIM,'('' NOEUD NO'',I6,''  EQUATION'',I6,''   CONTACT
     . SUR UN OBSTACLE FIXE'')')  NOD,IEQ1
      ELSE IF (ICODE1.EQ. 3)  THEN
         WRITE (IMPRIM,'('' NOEUD NO'',I6,''  EQUATION'',I6,''   CONTACT
     . DE DEUX SOLIDES''/34X,''EQUATION VIS A VIS'',I6)')
     .          NOD,IEQ1,NTYP(IEQ1,2)
      END IF
      ICODE2 = NTYP(IEQ2,1)
      IF (ICODE2.EQ. 4)  THEN
         WRITE (IMPRIM,'(17X,''EQUATION'',I6,''   FROTTEMENT'')')  IEQ2
      ELSE IF (ICODE2.EQ. 1)  THEN
         WRITE (IMPRIM,'(17X,''EQUATION'',I6,''   SIMPLE CHANGEMENT DE B
     .ASE'')')  IEQ2
      ELSE IF (ICODE2.EQ.-1)  THEN
         IF (ICODE1.NE.0)  THEN
            WRITE (IMPRIM,'(17X,''EQUATION'',I6,''   BLOQUEE EN CONDITIO
     .N AUX LIMITES'')')  IEQ2
         ELSE
            WRITE (IMPRIM,'('' NOEUD NO'',I6,''  EQUATION'',I6,''   BLOQ
     .UEE EN CONDITION AUX LIMITES'')')  NOD,IEQ2
         END IF
      ELSE IF (ICODE2.EQ.-2)  THEN
         IF (ICODE1.NE.0)  THEN
            WRITE (IMPRIM,'(17X,''EQUATION'',I6,''   BLOQUEE EN CONDITIO
     .N AUX LIMITES, DEPLACEMENT IMPOSE'')')  IEQ2
         ELSE
            WRITE (IMPRIM,'('' NOEUD NO'',I6,''  EQUATION'',I6,''   BLOQ
     .UEE EN CONDITION AUX LIMITES, DEPLACEMENT IMPOSE'')')  NOD,IEQ2
         END IF
      END IF
    1 CONTINUE
C
      END
