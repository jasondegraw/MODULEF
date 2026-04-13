      SUBROUTINE SDTTAE(M,XM,DM,NCOMMO,NTAB,NFIC1,NFIC2,NOPT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : TRANSFERER LES TABLEAUX 5 6 POUR LA S.D TAE D'UN FICHIER
C  ---   D'ACCES SEQUENTIEL NON FORMATTE (RESP. FORMATTE)SUR UN FICHIER
C         DE MEME ACCES FORMATTE (RESP. NON FORMATTE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C    M        : SUPER TABLEAU DE TRAVAIL EN EQUIVALENCE AVEC XM ET DM
C    NFSD     : NUMERO DU SUPPORT DE LA S.D DE NOM NOMSD
C    NCOMMO   : TABLEAU DE SAUVEGARDE DU COMMON ASSOCIE DE LONGEUR
C    NFIC1    : NUMERO DE SUPPORTDE LA S.D INITIALE
C    NFIC2    : NUMERO DE SUPPORT DE LA S.D FINALE
C    NTAB     : TABLEAU QUI CONTIENT LE PREMIER ENREGISTRMENT DE LA S.D
C    NOPT     : SENS DE L'ECRITURE
C               NOPT >=0 TRANSFERT D'UNE S.D NON FORNATTE EN UNE S.D
C               FORMATTE
C               NOPT <0 ON EFFECTUE L'OPERATION INVERSE
C    ICONT    : NOMBRE D'ENTIER DU PREMIER TABLEAU CONTENU DANS LE
C                TABLEAU ASSOCIE AUX CONTAINTES PARAMETRE QUI VAUT 10
C                DANS LES CAS STANDARTS
C  ...................................................................
C   PROGRAMMEUR : B.MULLER   JANVIER  1986   INRIA
C  ...................................................................
      PARAMETER (ICONT = 10)
      DOUBLE PRECISION DM(*)
      DIMENSION M(*),XM(*),NCOMMO(*) ,NTAB(*),L(2),NTYP(2),IA(2)
   10 FORMAT( 6I12 )
   50 FORMAT( 2I8 , (4E15.7) )
   60 FORMAT( 2I8 , (3D23.16) )
   70 FORMAT( 3I8 , (3E15.7) )
   80 FORMAT( 3I8 , (2D23.16) )
   90 FORMAT( 5 E 15.7 )
   91 FORMAT( 3 D 23.16)
C
C          BOUCLE SUR LES ELEMENTS NE
C         NTACE = NOMBRE DE TABLEAUX ASSOCIES A CHAQUE ELEMENT
C
      NE    = M(NCOMMO(9))
      NTACE = M(NCOMMO(9) + 2)
      DO 100 J = 1, NE
C
C        LECTURE ET ECRITURE DU TABLEAU TAE5
C
         IF (NOPT .GT. 0) THEN
            READ(NFIC1) LE ,(M(NCOMMO(18) + I -1) , I = 1 ,LE)
            WRITE(NFIC2,10) LE , (M(NCOMMO(18) + I - 1) , I = 1 , LE)
         ELSE
            READ(NFIC1,10) LE ,(M(NCOMMO(18) + I - 1) , I = 1 ,LE)
            WRITE(NFIC2) LE , (M(NCOMMO(18) + I - 1) , I = 1 , LE)
         ENDIF
C
C       LECTURE ET ECRITURE DES TABLEAUX ASSOCIES
C             ON RECHERCHE L'EXISTENCE OU NON DU TABLEAU DES CONTRAINTES
C
         I2  = M(NCOMMO(9) + 15)
         ICONTR = 1
         IF (I2 .EQ. 0 ) ICONTR = 0
         DO 110 K = 1 , NTACE
C
C         NIND = NOMBRE D'INDICE DU TABLEAU ASSOCIE IL EST <=2
            NTY  = M(NCOMMO(15) + 1 + 4 * (K - 1))
            NIND = M(NCOMMO(15) + 2 + 4 * (K - 1))
            IF (NOPT .GT. 0) THEN
               IF (NIND .EQ. 1) THEN
                  READ(NFIC1) LE , LE1 ,(M(NCOMMO(21) + I - 1)
     +              , I = 1 ,LE - 1)
                  IF ((K .EQ. NTACE) .AND. (ICONTR .EQ. 1)) THEN
C
C       TRAITEMENT PARTICULIER DU TABLEAU ASSOCIE AU CONTRAINTE S'IL
C        EXISTE ,SI ICONTR = 1,
C
                     IA(1)  = M(NCOMMO(21) + 1)
                     IA(2)  = M(NCOMMO(21) + 2)
                     NTYP(1) = M(NCOMMO(21) + 3)
                     NTYP(2) = M(NCOMMO(21) + 6)
                     L(1)   = IA(2) - IA(1)
                     L(2)   = LE -1 - IA(2)
                     WRITE(NFIC2,10) LE , LE1, (M(NCOMMO(21) + I -1)
     +                      , I = 1, IA(1))
                     DO 120 I = 1 , 2
                        IAD = NCOMMO(21) + IA(I) - 1
                        IF (NTYP(I) .EQ. 1)
     +                     WRITE(NFIC2,10) (M(IAD + I1), I1 = 1 ,L(I))
                        IF (NTYP(I) .EQ. 2)
     +                     WRITE(NFIC2,90) (XM(IAD + I1), I1 = 1 ,L(I))
                        IF (NTYP(I) .EQ. 5) THEN
                           IAD = IAD / 2
                           WRITE(NFIC2,91) (DM(IAD + I1),I1= 1,L(I)/2)
                        ENDIF
  120               CONTINUE
                    GOTO 110
                 ENDIF
                  IF (NTY .EQ. 2) WRITE(NFIC2,50) LE , LE1 ,
     +               (XM(NCOMMO(21) + I - 1) , I = 1 , LE - 1)
                  IF (NTY .EQ. 5) THEN
                     INDIDP  =(NCOMMO(21) + 1) / 2
                     WRITE(NFIC2,60) LE , LE1 ,
     +                  (DM(INDIDP + I - 1) , I = 1 , (LE - 1) / 2)
                  ENDIF
               ELSE
                  READ(NFIC1) LE , LE1 , LE2 ,(M(NCOMMO(21) + I - 1)
     +              , I = 1 ,LE - 2)
                  IF ((K .EQ. NTACE) .AND. (ICONTR .EQ. 1) ) THEN
C
C       TRAITEMENT PARTICULIER DU TABLEAU ASSOCIE AU CONTRAINTE S'IL
C        EXISTE ,SI ICONTR = 1,
                     IA(1)  = M(NCOMMO(21) + 1)
                     IA(2)  = M(NCOMMO(21) + 2)
                     NTYP(1) = M(NCOMMO(21) + 3)
                     NTYP(2) = M(NCOMMO(21) + 6)
                     L(1)   = IA(2) - IA(1)
                     L(2)   = LE -2 - IA(2)
                     WRITE(NFIC2,10) LE , LE1 , LE2,
     +                    (M(NCOMMO(21) + I -1) , I = 1, 10)
                     DO 130 I = 1 , 2
                        IAD = NCOMMO(21) + IA(I) - 1
                        IF (NTYP(I) .EQ. 1)
     +                     WRITE(NFIC2,10) (M(IAD + I1), I1 = 1 ,L(I))
                        IF (NTYP(I) .EQ. 2)
     +                     WRITE(NFIC2,90) (XM(IAD + I1), I1 = 1 ,L(I))
                        IF (NTYP(I) .EQ. 5) THEN
                           IAD = IAD / 2
                           WRITE(NFIC2,91) (DM(IAD + I1),I1= 1,L(I)/2)
                        ENDIF
  130               CONTINUE
                    GOTO 110
                  ENDIF
                  IF (NTY .EQ. 2) WRITE(NFIC2,70) LE , LE1 , LE2,
     +               (XM(NCOMMO(21) + I - 1) , I = 1 , LE - 2)
                  IF (NTY .EQ. 5) THEN
                     INDIDP  =(NCOMMO(21) + 1) / 2
                     WRITE(NFIC2,80) LE , LE1 , LE2,
     +                 (DM(INDIDP + I - 1) , I = 1 , (LE - 2) / 2)
                 ENDIF
              ENDIF
           ELSE
              IF (NIND .EQ. 1) THEN
                  IF ((K .EQ. NTACE) .AND. (ICONTR .EQ. 1) )THEN
C
C       TRAITEMENT PARTICULIER DU TABLEAU ASSOCIE AU CONTRAINTE S'IL
C        EXISTE ,SI ICONTR = 1,
                      READ(NFIC1,10) LE , LE1 ,(M(NCOMMO(21) + I - 1)
     +                    , I = 1 , ICONT)
                      IA(1)  = M(NCOMMO(21) + 1)
                      IA(2)  = M(NCOMMO(21) + 2)
                      NTYP(1) = M(NCOMMO(21) + 3)
                      NTYP(2) = M(NCOMMO(21) + 6)
                      L(1)   = IA(2) - IA(1)
                      L(2)   = LE -1 - IA(2)
                      DO 140 I = 1 , 2
                         IAD = NCOMMO(21) + IA(I) - 1
                         IF (NTYP(I) .EQ. 1)
     +                     READ(NFIC1,10) (M(IAD + I1), I1 = 1 ,L(I))
                         IF (NTYP(I) .EQ. 2)
     +                     READ(NFIC1,90) (XM(IAD + I1), I1 = 1 ,L(I))
                         IF (NTYP(I) .EQ. 5) THEN
                            IAD = (IAD + 1) / 2
                            READ(NFIC1,91) (DM(IAD + I1),I1= 1,L(I)/2)
                         ENDIF
  140                CONTINUE
                     WRITE(NFIC2) LE , LE1 ,(M(NCOMMO(21) + I - 1)
     +                          , I = 1 ,LE - 1)
                     GOTO 110
                  ENDIF
                 IF (NTY .EQ. 2) READ(NFIC1,50) LE , LE1 ,
     +               (XM(NCOMMO(21) + I - 1) , I = 1 , LE - 1)
                 IF (NTY .EQ. 5) THEN
                    INDIDP   = (NCOMMO(21) + 1) / 2
                    READ(NFIC1,60) LE , LE1 ,
     +               (DM(INDIDP + I - 1) , I = 1 , (LE - 1) / 2)
                 ENDIF
                 WRITE(NFIC2) LE , LE1 ,(M(NCOMMO(21) + I - 1)
     +              , I = 1 ,LE - 1)
              ELSE
                  IF ((K .EQ. NTACE) .AND. (ICONTR .EQ. 1)) THEN
C
C       TRAITEMENT PARTICULIER DU TABLEAU ASSOCIE AU CONTRAINTE S'IL
C        EXISTE ,SI ICONTR = 1,
                      READ(NFIC1,10) LE , LE1 ,LE2 ,
     +                    (M(NCOMMO(21) + I - 1) , I = 1 , ICONT)
                      IA(1)  = M(NCOMMO(21) + 1)
                      IA(2)  = M(NCOMMO(21) + 2)
                      NTYP(1) = M(NCOMMO(21) + 3)
                      NTYP(2) = M(NCOMMO(21) + 6)
                      L(1)   = IA(2) - IA(1)
                      L(2)   = LE -1 - IA(2)
                      DO 150 I = 1 , 2
                         IAD = NCOMMO(21) + IA(I) - 1
                         IF (NTYP(I) .EQ. 1)
     +                     READ(NFIC1,10) (M(IAD + I1), I1 = 1 ,L(I))
                         IF (NTYP(I) .EQ. 2)
     +                     READ(NFIC1,90) (XM(IAD + I1), I1 = 1 ,L(I))
                         IF (NTYP(I) .EQ. 5) THEN
                            IAD = (IAD + 1) / 2
                            READ(NFIC1,91) (DM(IAD + I1),I1= 1,L(I)/2)
                         ENDIF
  150                CONTINUE
                     WRITE(NFIC2) LE , LE1 ,LE2,
     +                        (M(NCOMMO(21) + I - 1) , I = 1 ,LE - 1)
                    GOTO 110
                  ENDIF
                 IF (NTY .EQ. 2) READ(NFIC1,70) LE , LE1 , LE2,
     +               (XM(NCOMMO(21) + I - 1) , I = 1 , LE - 2)
                 IF (NTY .EQ. 5) THEN
                    INDIDP  = (NCOMMO(21) + 1) / 2
                    READ(NFIC1,80) LE , LE1 , LE2,
     +               (DM(INDIDP + I - 1) , I = 1 , (LE - 2) / 2)
                 ENDIF
                 WRITE(NFIC2) LE , LE1 , LE2 ,(M(NCOMMO(21) + I - 1)
     +              , I = 1 ,LE - 2)
              ENDIF
           ENDIF
  110   CONTINUE
  100 CONTINUE
      END
