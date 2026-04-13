      SUBROUTINE RECAFO(M,NZ,NF,NOM,KX,NX,KY,NY,IATAUX,IATAUY,IATX,
     +                  IATY,IALPHA)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: RECUPERATION DES CARACTERISTIQUES D'UNE FONCTION.
C ---
C
C PARAMETRES D'ENTRE:
C ------------------
C  M  = SUPER-TABLEAU
C  NZ = TABLEAU NZ(16) DE SAUVEGARDE DU COMMON
C  NF = NUMERO DE LA FONCTION A TRAITER
C
C PARAMETRES DE SORTIE:
C --------------------
C  NOM            = NOM DE LA FONCTION
C  KX, KY         = ORDRES DES FONCTIONS DE BASE B-SPLINES
C  NX, NY         = NOMBRE DE COORDONNEES DES POINTS D'INTERPOLATION
C  IATAUX, IATAUY = ADRESSES DES TABLEAUX DE COORDONNEES DES POINTS
C                   D'INTERPOLATION
C  IATX, IATY     = ADRESSES DES TABLEAUX DE COORDONNEES DES POINTS DE
C                   RACCORD DES FONCTIONS B-SPLINES
C  IALPHA        = ADRESSE DU TABLEAU DE COEFFICIENTS D'INTERPOLATION
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: F. PALMA, INRIA ET UNIV. MALAGA, FEVRIER-88
C ....................................................................
      CHARACTER NOM*4,CHAR4*4
      DIMENSION M(*),NZ(16)
 1000 FORMAT(' %% ERREUR RECAFO; NF = ',I2,' PLUS GRAND QUE NFT = ',I2)
C INITIALISATION
      IMPRIM = IINFO('I')
      IF (M(M(NZ(6)+1)+2).LT.NF) THEN
       WRITE(IMPRIM,1000) NF,M(M(NZ(6)+1)+2)
       CALL ARRET(9878)
      ENDIF
C CARACTERISTIQUES GENERALES
      NOM = CHAR4(M(M(NZ(6)+1)+5*NF-2))
      KX  = M(M(NZ(6)+1)+5*NF-1)
      NX  = M(M(NZ(6)+1)+5*NF)
      KY  = M(M(NZ(6)+1)+5*NF+1)
      NY  = M(M(NZ(6)+1)+5*NF+2)
C DECALAGE DES FONCTIONS DEJA TRAITEES
      N  = 0
      NK = 0
      NN = 0
      IF (NF.GT.1) THEN
       DO 1 I=1,NF-1
        KKX = M(M(NZ(6)+1)+5*I-1)
        NNX = M(M(NZ(6)+1)+5*I)
        KKY = M(M(NZ(6)+1)+5*I+1)
        NNY = M(M(NZ(6)+1)+5*I+2)
        N   = N+NNX+NNY
        NK  = NK+NNX+KKX+NNY+KKY
        NN  = NN+2*NNX*NNY
    1  CONTINUE
      ENDIF
C CALCUL DES ADRESSES DES TABLEAUX
      IATAUX  = M(NZ(6)+23)+N
      IATAUY  = M(NZ(6)+23)+N+NX
      IATX    = NZ(15)+NK
      IATY    = NZ(15)+NK+NX+KX
      IALPHA = M(NZ(6)+45)+NN
      END
