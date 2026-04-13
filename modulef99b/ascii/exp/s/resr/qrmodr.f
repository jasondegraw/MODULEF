      SUBROUTINE QRMODR(M,MU,A,AA,AM,WW,V,VV,NCOL,NIVO,ALPHA,NCVEPR,
     +                  MBCL3,BCL4,NFBDCL,NCL,NCLRL,NCL1,NTDL,IMPRE,
     +                  NZBDCL,VVAUX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CE SP EST APPELE PAR LE MODULE QRMODU : VERSION SIMPLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PARAMETRES D ENTREE :
C --------------------
C MU     : TABLEAU DU PROFIL
C A      : TABLEAU ATR4 DE LA SD ATRI
C AA     : MATRICE PROFIL TRIANGULAIRE SUPERIEURE
C AM     : TABLEAU DE TRAVAIL DE DIMENSION NCOL * NCOL QUI CONTIENT
C          LA MATRICE A
C WW     : TABLEAUX AUXILIAIRE
C V      : LES VALEURS PROPRES
C VV     : LES VECTEURS PROPRES
C NCOL   : ORDRE DES MATRICES
C NIVO   : CF LE MODULE QRMODU
C ALPHA  : PARAMETRES DE TRANSLATION
C PARAMETRE DE SORTIE
C -------------------
C NCL1   : NOMBRE DE DL BLOQUES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F.FORGES LAN189 PARIS DECEMBRE 1977 . 1979 
C  MODIFICATION : AOUT 90  *
C  ...................................................................
      DIMENSION M(*),MU(*),A(*),AA(*),V(*),VV(*),WW(*),AM(*),MBCL3(*),
     +          BCL4(*),VVAUX(*),NZBDCL(22)
      NENTRE = 0
      IF (ALPHA.NE.0) CALL TRENSR(A,AA,MU,NCOL,ALPHA)
      EPS = 1.E-6
      IMPRE1 = MIN(IABS(IMPRE),3)
      CALL CHMC1R(MU,AA,NCOL,EPS,NENTRE,IMPRE1,AA,NRETOU)
      CALL FACT1R(MU,AA,A,NCOL)
      K  = 1
      K1 = 1
      DO 2 I=1,NCOL
         K2 = K1
         DO 1 J=I,NCOL
            AM(K) = A(K2)
            K2    = K2 + J
            K     = K + 1
1        CONTINUE
         K  = K + I
         K1 = K1 + I + 1
 2    CONTINUE
      IF (NIVO.EQ.0) THEN
C
C        CALCUL DES VALEURS PROPRES
C        --------------------------
C
         CALL MC04BR(AM,WW,WW(NCOL+1),NCOL,NCOL,WW(2*NCOL+1))
         CALL EA09CR(WW,WW(NCOL+1),V,NCOL,WW(2*NCOL+1))
      ELSE
         CALL EA06CR(AM,V,VV,NCOL,NCOL,NCOL,WW)
      ENDIF
C
C     CALCUL DES VECTEURS PROPRES DANS LA BASE INITIALE
C
      IF (NIVO.EQ.1)  CALL REMONR(AA,VV,MU,NCOL,NCOL)
C
C     VALEURS ET VECTEURS PROPRES SONT REORDONNES PAR ORDRE CROISSANT
C
      CALL REORDR(V,VV,NCOL,NCOL,NIVO,ALPHA)
C
C     CONDITIONS AUX LIMITES
C     ----------------------
C
      NCL1 = 0
      IF (NCL.NE.0) THEN
         CALL READRE(1,':ICO',IAICO,NTDL-NCOL,M,NSORT)
         CALL READRE(2,':VAUX',IAVAUX,NTDL-NCOL,M,ISORT)
         CALL CLVVPR(M,MBCL3,BCL4,NCOL,VV,NFBDCL,NCL1,NIVO,NIBDCL,NTDL,
     +               VVAUX,M(IAICO),M(IAVAUX),NZBDCL(2))
C
         IF (NCLRL.NE.0) THEN
            NDSM = 1
            DO 3 I=1,NCOL
               CALL RADLIR(M,M,M,NFBDCL,NCLRL,NDSM,VVAUX((I-1)*NCVEPR+1)
     +                     ,NZBDCL(2))
 3          CONTINUE
         ENDIF
      ENDIF
      END
