      SUBROUTINE HARDCP(CHOIX,CHOIX2)
      INTEGER CHOIX,CHOIX2
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     FAIT UN HARD_COPY DE L'ECRAN DU TERMINAL
C          CHOIX  = UN EVENTUEL CHOIX >=0  D'UN TERMINAL PARTICULIER 
C                   DE SORTIE
C                         0 -> PAS DE CHOIX ON LAISSE LE DRIVER 
C                              CHOISIR UNE SORTIE STANDARD POUR 
C                              L'INSTALATION 
C                        #0 -> ON CHOISI UN TERMINAL PARTICULIER POUR 
C                              LA SORTIE
C          CHOIX2 = UN EVENTUEL CHOIX >=0  SUR LES POSSIBILITEES 
C                                     COULEURS DU TERMINAL DE SORTIE 
C                                     CHOISI PRECEDEMENT
C                         0 PAS DE CHOIX: ON LAISSE LE DRIVER CHOISIR
C                            AUTOMATIQUEMENT SELON l'ECRAN  
C                         1 CHOIX D'UNE SORTIE N/B
C                         2 CHOIX D'UNE SORTIE COULEUR
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      REAL BIDON(4)
      INTEGER IBID(1)
C
      IBID(1)=0
      CALL PERFGN(35,BIDON,BIDON,BIDON,CHOIX,CHOIX2,0,IBID,' ')
      END
