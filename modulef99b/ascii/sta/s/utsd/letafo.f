      SUBROUTINE LETAFO(M,XM,DM,LM,NFSD,LPAGE,NEFSD,NOSD,NTASD)
C ************************************
C  BUT:ADRESSAGE ET LECTURE DES TABLEAUX ASSOCIES A UNE STRUCTURE
C      DE DONNEES SOUS FORME FORMATTEE
C ......................................................................
C PROGRAMMEUR: B. MULLER     ** INRIA  ** JANVIER 1986
C ----------------------------------------------------------------------
C  PARAMETRES D ENTREE:
C  --------------------
C       M:SUPER TABLEAU DE TRAVAIL EQUIVALENCE AVEC XM DM LM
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
      DOUBLE PRECISION DM(*)
      LOGICAL LM(*)
      CHARACTER*4 CHAR4
      DIMENSION M(*),NOSD(*),XM(*)
   10 FORMAT( 6 I8)
   20 FORMAT( I8 , (4E15.7) )
   30 FORMAT( I8 , (50L1) )
   40 FORMAT( I8 , (18A4) )
   50 FORMAT( I8 , (3D23.16) )
   60 FORMAT( I8 , (6E15.6) )
   70 FORMAT( ' %% ERREUR LETAFO : TYPE DE VALEUR ',I8,' INCONNU ')
   80 FORMAT( ' %% ERREUR LETAFO : ACCES SEQUENTIEL NON PROGRAMME ')
C
      IMPRIM = IINFO('I')
      IF (NFSD .LT. 0 ) THEN
         WRITE(IMPRIM,80)
         STOP
      ENDIF
      I=0
      IF(NTASD.EQ.0) RETURN
      DO  6  J=1,NTASD
              IA=0
              NTA = NOSD(I+1)
              LT  = NOSD(I+3)
              NTY=NOSD(I+4)
              CALL READRE(NTY,CHAR4(NTA),IA,LT,M,N)
              NOSD(I+2)=IA
C
C FICHIER EN ACCES SEQUENTIEL
C
              CONTINUE
              GOTO (100,200,300,400,500,600) NTY
      WRITE(IMPRIM,70) NTY
      CALL ARRET(82)
  100 CONTINUE
C     ECRITURE D'ENTIERS
      READ(NFSD,*) LE,(M(IA+K-1),K=1,LE)
      GOTO 4
  200 CONTINUE
C     ECRITURE DE REELS
      READ(NFSD,*) LE,(XM(IA+K-1),K=1,LE)
      GOTO 4
  300 CONTINUE
C     ECRITURE DE LOGIQUES
      READ(NFSD,30) LE,(LM(IA+K-1),K=1,LE)
      GOTO 4
  400 CONTINUE
C     ECRITURE DE CHARACTERES
      READ(NFSD,40) LE,(M(IA+K-1),K=1,LE)
      GOTO 4
  500 CONTINUE
C     ECRITURE DE DOUBLES PRECISIONS
      IA = (IA + 1) / 2
      READ(NFSD,*) LE,(DM(IA+K-1),K=1,LE/2)
      GOTO 4
  600 CONTINUE
C     ECRITURE DE COMPLEX
      READ(NFSD,60) LE,(XM(IA+K-1),K=1,LE)
              I=I+22
    4         I=I+22
    6 CONTINUE
    2 RETURN
      END
