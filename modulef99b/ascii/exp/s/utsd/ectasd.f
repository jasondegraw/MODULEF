      SUBROUTINE ECTASD(M,NFSD,LPAGE,NEFSD,NOSD,NTASD,NMETAS)
C ******************************************
C *                                        *
C *     UTILITAIRE ECTASD                  *
C *     -------------------                *
C *                                        *
C ******************************************
C
C BUT:ECRIRE SUR LE FICHIER DE NO LOGIQUE NFSD LES TABLEAUX ASSOCIES
C     A LA S.D
C ......................................................................
C
C PROGRAMMEUR:MARINA ROTTMAN   ** IRIA **
C VERSION 1  SEPTEMBRE 1977
C ----------------------------------------------------------------------
C PARAMETRES D ENTREE:
C --------------------
C       M:SUPER TABLEAU DE TRAVAIL
C       NFSD:INDICATEUR DE SUPPORT DE LA SD
C       LPAGE:NBRE DE MOTS D UNE PAGE DU FICHIER SI ACCES DIRECT
C       NEFSD:NUMREO DU DERNIER ENREGISTREMENT ECRIT
C       NOSD:TABLEAU DE LA SD,CONTIENT EN SEQUENCE,POUR TOUS LES
C            TABLEAUX ASSOCIES -LE NOM DU TABLEAU
C                              - L'ADRESSE DANS M
C                              - LE NOMBRE DE MOTS DE CE TABLEAU
C                              - LE TYPE DU TABLEAU
C                              - UN COMMENTAIRE DE 18 MOTS QUI INDIQUE,
C                                 EN CLAIR LE CONTENU DU TABLEAU
C       NTASD:NOMBRE DE TABLEAUX ASSOCIES A LA S.D
C       NMETAS:NOMBRE DE MOTS TRANSFERES SUR FICHIER
C ----------------------------------------------------------------------
      DIMENSION M(*),NOSD(*)
C
      IF(NTASD.EQ.0) RETURN
      I=0
      IF(NFSD) 1,2,3
C
C     FICHIER EN ACCES SEQUENTIEL
C
    3 DO  10  J=1,NTASD
              IA=NOSD(I+2)
              LE=NOSD(I+3)
              NMETAS=NMETAS+LE+1
              WRITE(NFSD) LE,(M(IA+K-1),K=1,LE)
              I=I+22
   10 CONTINUE
    2 RETURN
C
C     FICHIER EN ACCES DIRECT
C
    1     DO 4 J=1,NTASD
          IA=NOSD(I+2)
          L=NOSD(I+3)
          NMETAS=NMETAS+L
          CALL ESTASF(M,IA,L,-1,NFSD,LPAGE,NEFSD)
          I=I+22
    4     CONTINUE
      END
