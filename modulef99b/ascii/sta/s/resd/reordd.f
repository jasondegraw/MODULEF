      SUBROUTINE REORDD(V,VV,NCOL,NCVEPR,NIVO,ALFA)
C **********************************************************************
C      UTILITAIRE REORDD
C      ---------- -----
C **********************************************************************
C BUT : ON REORDONNE PAR ORDRE CROISSANT LES VALEURS PROPRES ET
C ---   LES VECTEURS PROPRES(EVENTUELLEMENT)
C       VERSION DOUBLE PRECISION
C PARAMETRES D'ENTREE
C -------------------
C V      : LES VALEURS PROPRES
C VV     : LES VECTEURS PROPRES
C NCOL   : NOMBRE DE VALEURS PROPRES
C NCVEPR : NOMBRE DE COMPOSANTES DES VECTEURS PROPRES
C NIVO   : =0 ; SEULES LES VALEURS PROPRES SONT ORDONNEES
C        : =1 ; LES VALEURS ET VECTEURS PROPRES SONT ORDONNEES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C ......................................................................
      DOUBLE PRECISION V,VV
      DIMENSION V(*),VV(NCVEPR,*)
      NCOL1=NCOL-1
      IF(NIVO.GE.1) GOTO 10
      DO 1  I=1,NCOL1
      I1=I+1
      DO 11 J=I1,NCOL
      IF(V(J).GE.V(I)) GOTO 11
      AUX=V(J)
      V(J)=V(I)
      V(I)=AUX
   11  CONTINUE
    1  CONTINUE
       GOTO 100
   10 CONTINUE
      DO 2 I=1,NCOL1
      I1=I+1
      DO 22 J=I1,NCOL
      IF(V(J).GE.V(I)) GOTO 22
      AUX=V(J)
      V(J)=V(I)
      V(I)=AUX
      DO 3 K=1,NCVEPR
      AUX=VV(K,J)
      VV(K,J)=VV(K,I)
      VV(K,I)=AUX
    3 CONTINUE
   22  CONTINUE
    2 CONTINUE
  100  IF(ALFA.EQ.0.) RETURN
       DO 5 I=1,NCOL
    5   V(I)=V(I)-ALFA
      END
