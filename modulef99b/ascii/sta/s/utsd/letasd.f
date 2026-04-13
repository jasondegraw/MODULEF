      SUBROUTINE LETASD(M,NFSD,LPAGE,NEFSD,NOSD,NTASD)
C ************************************
C *                                  *
C *  UTILITAIRE LETASD               *
C * ------------------               *
C *                                  *
C ************************************
C
C  BUT:ADRESSAGE ET LECTURE DES TABLEAUX ASSOCIES A UNE STRUCTURE
C      DE DONNEES
C ......................................................................
C PROGRAMMEUR:MARINA ROTTMAN     ** IRIA  **
C VERSION 1  SEPTEMBRE 1977
C ----------------------------------------------------------------------
C  PARAMETRES D ENTREE:
C  --------------------
C       M:SUPER TABLEAU DE TRAVAIL
C       NFSD:INDICATEUR DE SUPPORT DE LA SD
C       LPAGE:NBRE DE MOTS D'UNE PAGE DU FICHIER NFSD EN ACCES DIRECT
C       NEFSD:NUMERO-1 DU 1ER ENREGISTREMENT A LIRE
C       NOSD:TABLEAU DE LA SD,CONTIENT EN SEQUENCE,POUR TOUS LES
C            TABLEAUX ASSOCIES -LE NOM DU TABLEAU
C                              - L'ADRESSE DANS M
C                              - LE NOMBRE DE MOTS DE CE TABLEAU
C                              - LE TYPE DU TABLEAU
C                              - UN COMMENTAIRE DE 18 MOTS QUI INDIQUE,
C                                 EN CLAIR LE CONTENU DU TABLEAU
C       NTASD:NOMBRE DE TABLEAUX ASSOCIES A LA S.D
C EN SORTIE
C ---------
C      IA EST MIS A JOUR DANS TOUS LE TAB. NOSD
C      LES TABLEAUX ASSOCIES ONT ETE LUS
C ----------------------------------------------------------------------
      CHARACTER*4 CHAR4
      DIMENSION M(*),NOSD(*)
C
      I=0
      IF(NTASD.EQ.0) RETURN
      DO  10  J=1,NTASD
              IA=0
              NTA = NOSD(I+1)
              LT  = NOSD(I+3)
              NTY=NOSD(I+4)
              CALL READRE(NTY,CHAR4(NTA),IA,LT,M,N)
              NOSD(I+2)=IA
              IF (NFSD) 1,2,3
C
C FICHIER EN ACCES SEQUENTIEL
C
    3         READ(NFSD) LE,(M(IA+K-1),K=1,LE)
              GOTO 4
C
C FICHIER EN ACCES DIRECT
C
    1         CALL ESTASF(M,IA,LT,1,NFSD,LPAGE,NEFSD)
    4         I=I+22
   10 CONTINUE
    2 RETURN
      END
