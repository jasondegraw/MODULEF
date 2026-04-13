      SUBROUTINE NUPAG(NO,NBLOC,NPBLOC,B,NFBD,NEB,NP)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                    UTILITAIRE NUPAG
C                    -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RETROUVER LE NUMERO DE LA PAGE CONTENANT LA LIGNE NO A PARTIR
C  ----- D UN NUMERO APPROXIMATIF DE PAGE NP
C        SI LA PAGE EST EN M.C RETOUR
C        SINON SAUVEGARDE DE LA PAGE NP ET LECTURE DE LA BONNE PAGE
C
C  PARAMETRES D ENTREE :
C  --------------------
C  NO     : NO DE LA LIGNE DONT ON CHERCHE LA PAGE
C  NBLOC  : NBRE DE PAGES DU TABLEAU PAGINE
C  NPBLOC : NBLOC(1)=0 , NBLOC(I+1)=NO DE LA DERNIERE LIGNE DE LA PAGE I
C  B      : TABLEAU RECEPTEUR DE LA PAGE DE LA LIGNE NO EN M.C
C  NFBD   : VALEUR ABSOLUE DU NO DU FICHIER DE LA S.D B A ACCES DIRECT
C  NEB    : NO DE LA DERNIERE PAGE AVANT LE DERNIER TABLEAU DE LA S.D B
C
C  PARAMETRES D ENTREE ET DE SORTIE :
C  ----------------------------------
C  NP    : EN ENTREE NO DE LA PAGE M.S DE B ACTUELLEMENT EN M.C.
C          EN SORTIE NO DE LA PAGE M.S DE B EN M.C ET CONTENANT NO
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS FEVRIER 1978
C ......................................................................
C
      DIMENSION NPBLOC(*),B(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    7 FORMAT(131('%')/' ERREUR DANS NUPAG: NO=',I12,' > ORDRE DU TABLEAU
     +=',I12,' OU <0'/131('%'))
C
      L1=NPBLOC(NP)
      L2=NPBLOC(NP+1)
C
C     NO EST IL DANS LA PAGE NP ?
C
      IF(NO.GT.L2) GOTO 3
      IF(NO.LE.L1) GOTO 4
      RETURN
C
C     LE NO DE LA PAGE CONTENANT NO EST SUPERIEUR A NP
C
    3 L1=NP+1
            DO 5 L=L1,NBLOC
            NP1=L
            L2=NPBLOC(L+1)
            IF(NO.LE.L2) GOTO 6
    5       CONTINUE
C
    9 WRITE (IMPRIM,7) NO,NPBLOC(NBLOC+1)
      STOP
C
C     LE NO DE LA PAGE CONTENANT NO EST INFERIEURE A NP
C
    4 L2=NP-1
            DO 8 LL=1,L2
            NP1=NP-LL
            L1=NPBLOC(NP1)
            IF(NO.GT.L1) GOTO 6
    8       CONTINUE
      GOTO 9
C
C     SAUVEGARDE DE LA PAGE NP
C
    6 CALL ECRDIR(NFBD,NEB+NP,B)
      CALL LECDIR(NFBD,NEB+NP1,B)
      NP=NP1
      END
