      SUBROUTINE EXPNOP (M)
C
C***********************************************************************
C     BUT : EXPLOITATION DE LA S.D. NOPO : REALISATION DES TABLEAUX DE
C           TRAVAIL QUI EN SONT EXTRAITS (VOIR COMMENTAIRES LINOP1).
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      INTEGER         M(*)
      COMMON /ALNOPO/ NENOPO, NNOP0,IANOP0,LNOP0, NNOP1,IANOP1,LNOP1,
     .                        NNOP2,IANOP2,LNOP2, NNOP3,IANOP3,LNOP3,
     .                        NNOP4,IANOP4,LNOP4, NNOP5,IANOP5,LNOP5
      COMMON /CTFPAR/ NTDL,NOE,NE,CTFPA1(6),NEFR,CTFPA2(5)
      COMMON /CTFINT/ CTFIN1,NMAT,NDSR,CTFIN2(8)
C
      IMPRE  = IINFO ('BAVARD')
      IMPRIM = IINFO ('I')
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'(1X,72(''&'')/'' EXPNOP : EXPLOITA
     .TION DE LA S.D. NOPO DU MAILLAGE'')')
C
C - - RESTAURATION DE LA S.D.E. NOPO
C
      CALL ANEMZO (M,1)
*
      NDSR = M(IANOP2+ 1)
      NMAT = M(IANOP2+ 2)
      NE   = M(IANOP2+ 4)
      NOE  = M(IANOP2+14)
      NTDL = 2*NOE
C
C - - EXPLOITATION DES DONNEES DE LA S.D.E. NOPO :
C - - FICHIER DES TABLEAUX TAB0n0.DAT (VOIR LINOPG)
C
      CALL LINOP1 (M)
C
C - - IMPRESSIONS
C
      IF (IMPRE.GT.5)  CALL ENTCHA (M(IANOP0))
      CALL ACABAM (M,1,0)
C
      IF (IMPRE.GT.0)  WRITE (IMPRIM,'('' FIN DU MODULE EXPNOP''/1X,
     .72(''&'')/)')
C
      END
