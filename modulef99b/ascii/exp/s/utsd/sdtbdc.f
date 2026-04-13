      SUBROUTINE SDTBDC(M,XM,DM,NCOMMO,NFIC1,NFIC2,NOPT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRANSFERER LES TABLEAUX 3 4 5 6 POUR LA S.D BDCL D'UN FICHIER
C  ---   D'ACCES SEQUENTIEL NON FORMATTE (RESP. FORMATTE)SUR UN FICHIER
C         DE MEME ACCES FORMATTE (RESP. NON FORMATTE) DANS LE CAS OU
C         LE NUMERO D'OPTION DE STOKAGE DE LA S.D VAUT 1
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C    M        : SUPER TABLEAU DE TRAVAIL EN EQUIVALENCE AVEC XM ET DM
C    NFSD     : NUMERO DU SUPPORT DE LA S.D DE NOM NOMSD
C    NCOMMO   : TABLEAU DE SAUVEGARDE DU COMMON ASSOCIE DE LONGEUR
C    NFIC1    : NUMERO DE SUPPORTDE LA S.D INITIALE
C    NFIC2    : NUMERO DE SUPPORT DE LA S.D FINALE
C    NOPT     : SENS DE L'ECRITURE
C               NOPT >=0 TRANSFERT D'UNE S.D NON FORNATTE EN UNE S.D
C               FORMATTE
C               NOPT <0 ON EFFECTUE L'OPERATION INVERSE
C  ...................................................................
C   PROGRAMMEUR : B.MULLER   JANVIER  1986   INRIA
C  ...................................................................
      DOUBLE PRECISION DM(*)
      DIMENSION XM(*),M(*),NCOMMO(*)
   10 FORMAT( 6 I12)
   20 FORMAT( 2I8 , (4 E15.7) )
   30 FORMAT( I8 , (3 D23.16) )
C
      NTYB   = M(NCOMMO(9))
      NCART  = M(NCOMMO(9) + 1)
      NCLRL  = M(NCOMMO(9) + 2)
C
C     LECTURE  ET ECRITURE DES TABLEAUX BDC3 ET BDC4
      IA3    = NCOMMO(12)
      IA4    = NCOMMO(15)
      DO 100 I=1,NCART
         IF (NOPT .GE. 0 )  THEN
            READ(NFIC1) LE , L3 , (M(IA3 - 1 + J),J = 1 , L3),
     +                    NBREMO,(M(IA4 + J - 1),J=1,NBREMO)
C
C       SUR FICHIER FORMATTE SEPARATION DES TABLEAUX BDC3 ET BDC4
C       ON LES ECRITS SUR DEUX ENREGISTREMENTS
C        LE PREMIER CONTENANT LE :LE NOMBRE DE MOTS DES DEUX
C       ENREGISTREMENTS ET LE TABLEAU BDC3 POUR LA CARTE CONCERNEE
C
            WRITE(NFIC2,10) LE ,L3 ,(M(IA3 -1 + J), J = 1 , L3)
            IF (NTYB .EQ. 2) WRITE(NFIC2,20) NBREMO,(XM(IA4 + J - 1),
     +         J = 1 , NBREMO)
            IF (NTYB .EQ. 5) THEN
               INDIDP = (IA4  + 1)/ 2
               WRITE(NFIC2,30) NBREMO,(DM(INDIDP + J - 1),
     +         J = 1 , NBREMO / 2)
           ENDIF
         ELSE
            READ(NFIC1,10) LE ,L3 ,(M(IA3 -1 + J), J = 1 , L3)
            IF (NTYB .EQ. 2) READ(NFIC1,20) NBREMO,(XM(IA4 + J - 1),
     +         J = 1 , NBREMO)
            IF (NTYB .EQ. 5)  THEN
               INDIDP = (IA4 + 1) / 2
               READ(NFIC1,30) NBREMO,(DM(INDIDP + J - 1),
     +         J = 1 , NBREMO / 2)
           ENDIF
            WRITE(NFIC2) LE , L3 , (M(IA3 - 1 + J),J = 1 , L3),
     +                    NBREMO,(M(IA4 + J - 1),J=1,NBREMO)
         ENDIF
  100 CONTINUE
C
C    LECTURE ET ECRITURE DES TABLEAUX 5 ET 6 SOUS LES MEMES CONDITIONS
C         QUE LES TABLEAUX 3 ET 4
C
         IA5    = NCOMMO(18)
         IA6    = NCOMMO(21)
         DO 200 I=1,NCLRL
           IF (NOPT .GE. 0 )  THEN
              READ(NFIC1) LE , L3 , (M(IA5 - 1 + J),J = 1 , L3),
     +                    NBREMO,(M(IA6 + J - 1),J = 1,NBREMO)
            WRITE(NFIC2,10) LE ,L3 ,(M(IA5 -1 + J), J = 1 , L3)
            IF (NTYB .EQ. 2) WRITE(NFIC2,20) NBREMO,(XM(IA6 + J - 1),
     +         J = 1 , NBREMO)
            IF (NTYB .EQ. 5) THEN
               INDIDP = (IA6 + 1) / 2
               WRITE(NFIC2,30) NBREMO,(DM(INDIDP + J - 1),
     +         J = 1 , NBREMO / 2)
            ENDIF
         ELSE
            READ(NFIC1,10) LE ,L3 ,(M(IA5 -1 + J), J = 1 , L3)
            IF (NTYB .EQ. 2) READ(NFIC1,20) NBREMO,(XM(IA6 + J - 1),
     +         J = 1 , NBREMO)
            IF (NTYB .EQ. 5) THEN
                INDIDP = (IA6 + 1) / 2
                READ(NFIC1,30) NBREMO,(DM(INDIDP + J - 1),
     +         J = 1 , NBREMO / 2)
            ENDIF
            WRITE(NFIC2) LE , L3 , (M(IA5 - 1 + J),J = 1 , L3),
     +                    NBREMO,(M(IA6+J - 1),J=1,NBREMO)
         ENDIF
  200 CONTINUE
      END
