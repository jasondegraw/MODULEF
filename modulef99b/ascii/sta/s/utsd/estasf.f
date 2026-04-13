      SUBROUTINE ESTASF(M,IA,L,NELC,NFID,LPAGE,NEFI)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP ESTASF
C                  -------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ENTREE SORTIE DU TABLEAU D ADRESSE IA DE M DE L MOTS DANS LES
C        ENREGISTREMENTS NEFI+1,NEFI+2,... DU FICHIER NFID EN ACCES
C        DIRECT,CHAQUE PAGE A LPAGE MOTS
C
C  PARAMETRES D ENTREE :
C  --------------------
C  M SUPER-TABLEAU
C  IA : ADRESSE DANS M DU TABLEAU A TRANSFERER
C  L NBRE DE SES MOTS
C  NELC NO LECTURE=+1,ECRITURE=-1
C  NFID : NO DU FICHIER EN ACCES DIRECT
C  LPAGE : NBRE DE MOTS D UNE PAGE
C
C  PARAMETRES D ENTREE ET DE SORTIE :
C  ----------------------------------
C  NEFI : NO-1 DU 1-ER ENREGISTREMENT A ECRIRE OU LIRE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN 189 ET IRIA OCTOBRE 1977
C ......................................................................
      DIMENSION M(*)
C
      NFI=NFID
      IF(NFI.LT.0) NFI=-NFID
C
      NBPAG=L/LPAGE
      MDPAGE=L-NBPAG*LPAGE
      IA1=IA
      IALOPT = 0
      CALL READRE(1,':LOP',IALOPT,LPAGE,M,ICODE)
      IF(NBPAG.LE.0) GOTO 1
C
C     TRANSFERT DES PAGES COMPLETES
         DO 4 I=1,NBPAG
         NEFI=NEFI+1
         IF(NELC) 2,3,3
    3    CALL LECDIR(NFI,NEFI,M(IA1))
         GOTO 5
    2    CALL ECRDIR(NFI,NEFI,M(IA1))
    5    IA1=IA1+LPAGE
    4    CONTINUE
C     TRANSFERT DES MDPAGE MOTS DE LA DERNIERE PAGE
C
    1 IF(MDPAGE) 6,6,7
    7 NEFI=NEFI+1
      IF(NELC) 8,9,9
    9 CALL LEPDIR(NFI,NEFI,M(IA1),MDPAGE)
      GOTO 6
    8 CALL ECPDIR(NFI,NEFI,M(IA1),MDPAGE,LPAGE,M(IALOPT))
C
    6 CONTINUE
      CALL TUER(':LOP',M)
      RETURN
      END
