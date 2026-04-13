       SUBROUTINE LSVVPR(M,NFVVPR,ICVVPR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        UTILITAIRE LSVVPR DE LA SD VVPR
C        -------------------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C LECTURE DES TABLEAUX VVP3 ET VVP4 DE LA SD VVPR
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977
C  MODIFICATION : AOUT 90
C ......................................................................
      DIMENSION M(*)
 100  FORMAT ('0ERREUR : LA LECTURE DE LA SD VVPR EST DEMANDEE AVEC NFVV
     +PR NEGATIF OU NUL')
C
      IMPRIM = IINFO('I')
C
      IF (NFVVPR.GT.0) THEN
         READ (NFVVPR) LE,(M(M(ICVVPR+11)+I-1),I=1,LE)
         M(ICVVPR) = M(ICVVPR)+1
         IF (M(M(ICVVPR+8)+6).NE.0) THEN
            READ (NFVVPR) LE,(M(M(ICVVPR+14)+I-1),I=1,LE)
            M(ICVVPR) = M(ICVVPR)+1
         ELSE
            RETURN
         ENDIF
      ELSE
         WRITE (IMPRIM,100)
         STOP
      ENDIF
      END
