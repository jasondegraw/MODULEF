      SUBROUTINE ECRVCU (ZONE,DEB,FIN,NNCV,RTVCU,NBGROU,NBNOD,TVCUL)
C
C***********************************************************************
C     BUT : IMPRESSION DES DONNEES SIMPLE PRECISION RELATIVES AU CONTACT
C           POUR UNE ZONE DE CONTACT DETERMINEE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, MARS 1990                    :
C-----------------------------------------------------------------------
C
      INTEGER         DEB,FIN,NBGROU(NBZC),NBNOD(NBZC,*),NNCV(2,NBNC),
     .                ZONE
      REAL            RTVCU(NBZC),TVCUL(NBZC,*)
      COMMON /CTFPAR/ NTDL,CTFPA1(4),NBZC,CTFPA2,NBNC,CTFPA3(7)
      COMMON /CTFINT/ CTFIN1(6),NBGRM,CTFIN2(4)
C
      IW = IINFO ('I')
C
C - - VALEURS LIMITES ADMISES POUR LES DEPLACEMENTS NORMAUX
C
      IF (RTVCU(ZONE).LT.1.E15)  THEN
         IF (RTVCU(ZONE).NE.0.)  THEN
            WRITE (IW,'(/18X,''CONTACT SYMETRIQUE AVEC EXTENSION PERMISE
     .'')')
            VCU = RTVCU(ZONE)
            WRITE (IW,'(18X,''VALEUR LIMITE VCU '',G13.6)')  VCU
         ELSE
            WRITE (IW,'(/18X,''CONTACT SYMETRIQUE'')')
         END IF
      ELSE
         WRITE (IW,'(/18X,''CONTACT SYMETRIQUE AVEC EXTENSION PERMISE'')
     .')
         VCU = RTVCU(ZONE)
         IF (VCU.LT.1.E15)  THEN
            WRITE (IW,'(18X,''VALEUR LIMITE VCU '',G13.6)')  VCU
         ELSE
            IDEB = DEB
            NBGR = NBGROU(ZONE)
            DO 1 I=1,NBGR
            VCU  = TVCUL(ZONE,I)
            IFIN = IDEB-1+NBNOD(ZONE,I)
            WRITE (IW,'(18X,''NOEUDS'',I5,''  A'',I5,''  VALEUR LIMITE V
     .CU '',G13.6)')  NNCV(1,IDEB),NNCV(1,IFIN),VCU
            IDEB = IFIN+1
    1       CONTINUE
         END IF
      END IF
C
      END
