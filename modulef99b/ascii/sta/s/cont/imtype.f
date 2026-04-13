      SUBROUTINE IMTYPE (NTYP)
C
C***********************************************************************
C     BUT : IMPRESSION DES CARACTERISTIQUES DES EQUATIONS DE CONTACT
C           ET FROTTEMENT (TABLEAU NTYP).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1990                 :
C-----------------------------------------------------------------------
C
      INTEGER         NTYP(NTDL,2)
      COMMON /CTFPAR/ NTDL,NOE,CTFPA1(13)
C
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.LE.10)  RETURN
      IW = IINFO ('I')
      WRITE (IW,'(/8X,72(1H+)/8X,''* CARACTERISATION DES EQUATIONS''//)'
     .)
C
      DO 1 NOD=1,NOE
      IEQ2  = 2*NOD
      IEQ1  = IEQ2-1
      ICODE = NTYP(IEQ1,1)
      IF (ICODE.EQ.2 .OR. ICODE.EQ.3)  THEN
         IF (ICODE.EQ.2)  THEN
            WRITE (IW,'(10X,''NOEUD NO'',I6,''  EQUATION'',I6,''   CONTA
     .CT SUR UN OBSTACLE FIXE'')')  NOD,IEQ1
         ELSE
            WRITE (IW,'(10X,''NOEUD NO'',I6,''  EQUATION'',I6,''   CONTA
     .CT DE DEUX SOLIDES''/34X,''EQUATION VIS A VIS'',I6)')
     .             NOD,IEQ1,NTYP(IEQ1,2)
         END IF
         ICODE = NTYP(IEQ2,1)
         IF (ICODE.EQ.4)  THEN
            WRITE (IW,'(26X,''EQUATION'',I6,''   FROTTEMENT'')')
     .             IEQ2
         ELSE IF (ICODE.LT.0)  THEN
            WRITE (IW,'(26X,''EQUATION'',I6,''   BLOQUEE EN CONDITION AU
     .X LIMITES'')')  IEQ2
         END IF
      END IF
    1 CONTINUE
C
      END
