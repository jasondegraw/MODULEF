      SUBROUTINE ESVVPR(M,NFVVPR,NMEVVP,ICVVPR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        UTILITAIRE ESVVPR DE LA SD VVPR
C        -------------------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ECRITURE DES TABLEAUX VVP3 ET VVP4 DE LA SD VVPR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C  MODIFICATION : AOUT 90
C ......................................................................
      DIMENSION M(*)
  100 FORMAT('0ERREUR : L ECRITURE DE LA SD VVPR EST DEMANDEE AVEC NFVVP
     +R NEGATIF OU NUL')
C
      IMPRIM = IINFO('I')
C      IMPRE  = IINFO('BAVARD')    OPTIM
C
      IF (NFVVPR.LE.0) THEN
         WRITE (IMPRIM,100)
         STOP
      ENDIF
      NEBER  = M(M(ICVVPR+8)+4)
      NEXVEC = M(M(ICVVPR+8)+6)
      CALL TYPMOT(M(M(ICVVPR+8)),NBREMO)
      LE = (1+NEBER)*NBREMO*M(M(ICVVPR+8)+1)
      WRITE (NFVVPR) LE,(M(M(ICVVPR+11)+I-1),I=1,LE)
      NMEVVP    = NMEVVP+LE+1
      M(ICVVPR) = M(ICVVPR)+1
      IF (NEXVEC.NE.0) THEN
         CALL TYPMOT(M(M(ICVVPR+8)+2),NBREMO)
         LE = NBREMO*M(M(ICVVPR+8)+3)*M(M(ICVVPR+8)+1)
         WRITE (NFVVPR) LE,(M(M(ICVVPR+14)+I-1),I=1,LE)
         NMEVVP    = NMEVVP+LE+1
         M(ICVVPR) = M(ICVVPR)+1
      ENDIF
      END
