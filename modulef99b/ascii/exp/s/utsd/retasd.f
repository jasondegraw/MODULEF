      SUBROUTINE RETASD(M,NFSD,NOSD,NTASD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RETROUVER EN MEMOIRE DES TABLEAUX ASSOCIES A UNE STRUCTURE
C  ---   DE DONNEES DE FICHIER NFSD
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  NOSD : TABLEAU DE LA SD,CONTIENT EN SEQUENCE,POUR TOUS LES
C         TABLEAUX ASSOCIES : NOM , ADRESSE , NOMBRE DE MOT
C                             TYPE , COMMENTAIRE
C  NTASD : NOMBRE DE TABLEAUX ASSOCIES A LA S.D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN     ** IRIA  **  1977
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NOSD(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT(' %% ERREUR RETASD :UN TABLEAU ASSOCIE N EST PAS EN M.C')
C
      I=0
      IF(NTASD.EQ.0) RETURN
      DO  10  J=1,NTASD
      IF(NOSD(I+2).EQ.0)
     +CALL TROUVE(NYP,CHAR4(NOSD(I+1)),NOSD(I+2),NOSD(I+3),N,M)
      IF(NOSD(I+2).EQ.0) GO TO 5
      I=I+22
   10 CONTINUE
      RETURN
C
    5 WRITE (IMPRIM,100)
      CALL IMATAB(M)
      STOP
      END
