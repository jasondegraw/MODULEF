      SUBROUTINE CNVELA(M,NOMFIC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  PROGRAMME CNVELA  ( AACNVELA )
C                  ----------------
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE ELAPLA
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  MOFIF PAR   : R.  PIERROT     CEBTP SEPT 1988 MODIF
C              CONSTANTES DE PLASTIFICATION VARIABLES PAR SOUS DOMAINES
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,MI(1020)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE
     &             ,IMPLEC,INILEC,FILLER
      CHARACTER*72 NOMFIC,NOMFIS,NOMFIM,OUINON*4,NOMSD*4
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      DOUBLE PRECISION TENS(21),DCPLAS(60),OMEGA,RO,LAMBDA
C
      WRITE (IMPRIM,100)
C
C  AFFECTATION DU FICHIER DES DONNEES
C  ----------------------------------
      WRITE (IMPRIM,110)
      CALL LIBCAR(NOMFIC)
      NOMFIS = NOMFIC
      NFDATA = 37
      CALL TRUNIT (NFDATA)
      CALL OUVRIS(NFDATA,NOMFIC,' ',0)
C
C  APPEL DES MODULES PREPAC , ASSMUA , ASEMBV , CLIMPC , CHOLPC ,
C  ------------------DRCHPC , ELAP2A ET IMTAE
C
C    LES FICHIERS ( NOM ET NIVEAU )
C    ------------------------------
C
      NOMSD = 'MAIL'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NOMFIM = NOMFIC
      CALL LECTU1(1,NIMAIL)
      WRITE (NFDATA,520) NOMFIC,NIMAIL
C
      WRITE (IMPRIM,130)
      CALL LECTU2(1,NDSM,NTYP)
   17 WRITE (IMPRIM,210)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 17
      IF ( ITEST ) THEN
         WRITE (IMPRIM,215)
         CALL  LECTU1(1,ND)
      ELSE
         WRITE (IMPRIM,211)
         GO TO 17
      END IF
      WRITE (NFDATA,500) NDSM,NTYP,ND
C
      NOMSD = 'TAE '
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NOMFIM = NOMFIC
      CALL LECTU1(1,NITAE)
      WRITE (NFDATA,520) NOMFIC,NITAE
C
   18 WRITE (IMPRIM,220)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 18
      IF ( ITEST ) THEN
         IEBDCL=1
         NOMSD = 'BDCL'
         WRITE (IMPRIM,120) NOMSD
         CALL LIBCAR(NOMFIC)
         NOMFIM = NOMFIC
         CALL LECTU1(1,NIBDCL)
         WRITE (NFDATA,500) IEBDCL
         WRITE (NFDATA,520) NOMFIC,NIBDCL
      ELSE
         IEBDCL=0
         WRITE (NFDATA,500) IEBDCL
      END IF
C
C
      NOMSD = 'COOR'
      WRITE (IMPRIM,120) NOMSD
      CALL LIBCAR(NOMFIC)
      NOMFIM = NOMFIC
      CALL LECTU1(1,NICOOR)
      WRITE (NFDATA,520) NOMFIC,NICOOR
C
C  S.D. DE SORTIE
C
      NOMSD = 'TAES'
      WRITE (IMPRIM,125) NOMSD
      CALL LIBCAR(NOMFIC)
      NOMFIM = NOMFIC
      CALL LECTU1(1,NITAES)
      WRITE (NFDATA,520) NOMFIC,NITAES
C
C  LES TABLEAUX ASSOCIES
C
   14 WRITE(IMPRIM,610)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 14
      NTTAES=0
      IF ( ITEST ) THEN
         WRITE(IMPRIM,620)
         CALL LECTU1(1,NTTAES)
      END IF
      WRITE(NFDATA,500) NTTAES
C
C S.D  DE SORTIE BS
C
   15 WRITE (IMPRIM,630)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF ( ISORT ) GO TO 15
      IF ( ITEST ) THEN
        NTTB = 1
        NOMSD = 'BS  '
        WRITE (IMPRIM,125)  NOMSD
        CALL LIBCAR(NOMFIC)
        NOMFIM = NOMFIC
        CALL LECTU1(1,NIBS)
        WRITE (NFDATA,500) NTTB
        WRITE (NFDATA,520) NOMFIC,NIBS
      ELSE
        NTTB = 0
        WRITE (NFDATA,500) NTTB
      END IF
C
      WRITE (IMPRIM,140)
      CALL LECTU1(1,IMPRTA)
      WRITE (NFDATA,500) IMPRTA
C
C  LECTURE DES DONNEES POUR ELAPLA ET ECRITURE SUR NFDATA
C
      WRITE(IMPRIM,330)
      CALL LECTU1(1,NDIM)
      WRITE ( IMPRIM,340)
      CALL LECTU1(1,NDSD)
      WRITE (IMPRIM,350)
      CALL LECTU1(1,NOTEL)
      WRITE (IMPRIM,360)
      CALL LECTU1(1,IOPLAS)
C
      WRITE (NFDATA,500)  NDIM,NDSD,NOTEL,IOPLAS
C
C CONSTANTES DE PLASTICITE
C
C     IF ( IOPLAS.EQ.1 )  THEN
C        WRITE ( IMPRIM,370 )
C        CALL LIBRDP(DCPLAS(1))
C     ELSE
C        WRITE (IMPRIM,380)
C        CALL LIBRDP(DCPLAS(1))
C        CALL LIBRDP(DCPLAS(2))
C     END IF
C
C     WRITE(NFDATA,540) DCPLAS
C
      DO 20  K = 1 ,NDSD
         WRITE(IMPRIM,390 )K
          IF ( IOPLAS . EQ . 1 ) THEN
            WRITE(IMPRIM,370)
            CALL LIBRDP ( DCPLAS(K))
          ELSE
            WRITE(IMPRIM,380)
            K1=2*K-1
            CALL LIBRDP(DCPLAS(K1))
            CALL LIBRDP(DCPLAS(K1+1))
          ENDIF
 20   CONTINUE
        LL= NDSD
          IF ( IOPLAS . NE . 1 )LL = LL+LL
        WRITE(NFDATA,540)(DCPLAS(K),K=1,LL)
C
C TENSEUR DE RIGIDITE (E,NU...)
C
      IF ( NOTEL.GT.0 ) THEN
         DO 10 K=1,NDSD
         WRITE(IMPRIM,390) K
         WRITE (IMPRIM,400)
         CALL LIBRDP(TENS(1))
         CALL LIBRDP(TENS(2))
C
         WRITE (NFDATA,540) TENS(1),TENS(2)
C
   10    CONTINUE
      ELSE
         IF ( NDIM.EQ.2 ) NDIM2=6
         IF ( NDIM.EQ.3 ) NDIM2=21
         DO 11 K=1,NDSD
         WRITE (IMPRIM,390) K
         WRITE (IMPRIM,405)
            DO 12 KK=1,NDIM2
            CALL LIBRDP(TENS(KK))
   12       CONTINUE
C
         WRITE (NFDATA,540) (TENS(KK),KK=1,NDIM2)
C
   11    CONTINUE
      END IF
C
C  CHOIX DE L'ALGORITHME ELASTOPLASTIQUE
C
      WRITE (IMPRIM,410)
      CALL LECTU1(1,NALG)
C
      WRITE (NFDATA,500) NALG
C
      IF ( NALG.EQ.4 ) THEN
         WRITE (IMPRIM,420)
         CALL LIBRDP(LAMBDA)
C
         WRITE (NFDATA,540) LAMBDA
C
      ELSE
         IF ( NALG.EQ.3 ) THEN
            WRITE (IMPRIM,430)
            CALL LIBRDP(OMEGA)
            CALL LIBRDP(RO)
C
            WRITE (NFDATA,540) OMEGA,RO
C
         END IF
      END IF
C
C  NOMBRE MAXIMUM D'ITERATIONS
C
      WRITE ( IMPRIM,440 )
      CALL LECTU1 (1,NMAXIT)
C
      WRITE (NFDATA,500) NMAXIT
C
C  CONTENU DES TABLEAUX ASSOCIES
C
      IF ( NTTAES.NE.0 ) CALL LITAB(NTTAES,NFDATA,'TAES',NRET)
C
      NOMFIC=NOMFIS
      CLOSE(NFDATA)
C
C 100 FORMAT(79('*'),/,' CONVERSATIONAL DATA CREATION OF ELAPL          #GB
C    &A',/,79('*'),/)                                                   #GB
C 110 FORMAT(4X,'-- NAME OF DATA FILE TO CREATE ?')                     #GB
C 120 FORMAT(4X,'-- FILE NAME AND LEVEL OF THE INPUT D.S. ',A,' ?')     #GB
C 125 FORMAT(4X,'-- FILE NAME AND LEVEL OF THE OUTPUT D.S. ',A,' ?')    #GB
C 130 FORMAT(4X,'-- NUMBER OF LOAD CASES          (NDSM) ?',/,          #GB
C    &       4X,'   TYPE OF VALUES OF THE PROBLEM (NTYP) ?')            #GB
C 140 FORMAT(4X,'-- PRINT PARAMETER OF THE SOLUTION ?')                 #GB
C 210 FORMAT(4X,'-- THE NUMBER OF D.O.F. PER NODE IS CONSTANT (YES-NO)  #GB
C    & ?')                                                              #GB
C 211 FORMAT(4X,' THE NUMBER OF D.O.F. PER NODE MUST BE CONSTANT IN ',  #GB
C    &'THE PRESENT STATE OF THE MODULE ')                               #GB
C 215 FORMAT(4X,'-- NUMBER OF D.O.F. PER NODE ?')                       #GB
C 220 FORMAT(4X,'-- ARE THERE IMPOSED BOUNDARY CONDITIONS (YES-NO)      #GB
C    & ?')                                                              #GB
C 330 FORMAT(4X,'-- SPACE DIMENSION                (NDIM) ?')           #GB
C 340 FORMAT(4X,'-- TOTAL NUMBER OF SUB-DOMAINS    (NDSD) ? ')          #GB
C 350 FORMAT(4X,'-- NATURE OF THE PROBLEM ?',/,                         #GB
C    &       10X,' NOTEL>0   ISOTROPIC',/,                              #GB
C    &       10X,' NOTEL=1   PLANE CONTRAINTE ',/,                      #GB
C    &       10X,' NOTEL=2  PLANE  DEFORMATIONS ',/,                    #GB
C    &       10X,' NOTEL<0   NON-ISOTROPIC ' )                          #GB
C 360 FORMAT(4X,'-- PLASTICITY CRITERION,IOPLAS=1 VON MISES',           #GB
C    &          ' ,=2 DRUCKER-PRAGER  ? ')                              #GB
C 370 FORMAT(4X,'-- PLASTICITY THRESHOLD,SIGMAY(REAL D.P.) ? ')         #GB
C 380 FORMAT(4X,'-- ENTER THE COHESION CONSTANT(C) AND THE ANGLE ',     #GB
C    &          'OF FRICTION(PHI),REAL D.P. ')                          #GB
C 390 FORMAT(4X,'-- DESCRIPTION OF SUB-DOMAIN NO ',I4)                  #GB
C 400 FORMAT(4X,'-- ENTER E(YOUNG''S MODULUS) ET NU(POISSON COEFF) ',   #GB
C    &          ' REAL D.P.  ')                                         #GB
C 405 FORMAT(4X,'-- COMPONENTS OF THE ELASTICITY TENSOR TENSEL(I,J)?',  #GB
C    &             '(IN THE ORDER ,SEE BROCHURE',/,7X,'ELAPLA)')        #GB
C 410 FORMAT(4X,'-- CHOICE OF ALGORITHM ?,  (NALG)',/,                  #GB
C    &       10X,' 1  BERMUDEZ-VIANO ALG. WITH OMEGA=0.8 RHO=0.8 ',/    #GB
C    &      ,10X,' 2  B. MERCIER ALG. WITH LAMBDA=1.75  ',/,            #GB
C    &       10X,' 3  BERMUDEZ-VIANO ALG. ,PARAMETERS CHOSEN',/,        #GB
C    &       10X,' 4  MERCIER ALG. ,PARAMETERS CHOSEN')                 #GB
C 420 FORMAT(4X,'-- ENTER LAMBDA (REAL D.P.) 0.5<=DLAMDA<=3.  ')        #GB
C 430 FORMAT(4X,'-- ENTER OMEGA ET RHO (REALS D.P.) ',/,                #GB
C    &       10X,'  0.<OMEGA<=1. ',/,                                   #GB
C    &       10X,' 0.5<=RHO<1. ')                                       #GB
C 440 FORMAT(4X,'-- MAXIMUM NUMBER OF ITERATIONS ?  ')                  #GB
C 500 FORMAT(12I6)                                                      #GB
C 520 FORMAT(1X,A,/,I6)                                                 #GB
C 530 FORMAT(1X,5(1X,G15.8))                                            #GB
C 540 FORMAT(   4(1X,D15.8))                                            #GB
C 550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #GB
C 610 FORMAT(4X,'-- ARE THERE ASSOCIATED TABLES (YES-NO) ?')            #GB
C 620 FORMAT(4X,'-- NUMBER OF TABLES TO ASSOCIATE WITH THE D.S. TAES ?')#GB
C 630 FORMAT(4X,'-- DO YOU WANTED THE DISPLACEMENTS (YES-NO) ?')        #GB
C
  100 FORMAT(79('*'),/,' CREATION CONVERSATIONNELLE DES DONNEES DE ELAPL#F
     &A',/,79('*'),/)                                                   #F
  110 FORMAT(4X,'-- NOM DU FICHIER A CREER ?')                          #F
  120 FORMAT(4X,'-- NOM ET NIVEAU DE LA S.D.E. ',A,' ?')                #F
  125 FORMAT(4X,'-- NOM ET NIVEAU DE LA S.D.S. ',A,' ?')                #F
  130 FORMAT(4X,'-- NOMBRE DE CAS DE CHARGE      (NDSM) ?',/,           #F
     &       4X,'   TYPE DES VALEURS DU PROBLEME (NTYP) ?')             #F
  140 FORMAT(4X,'-- PARAMETRE D''IMPRESSION DE LA SOLUTION ?')          #F
  210 FORMAT(4X,'-- LE NOMBRE DE DL PAR NOEUD EST T''IL CONSTANT (OUI-NO#F
     &N) ?')                                                            #F
  211 FORMAT(4X,' LE NOMBRE DE DL PAR NOEUD DOIT ETRE CONSTANT DANS ',  #F
     &'L''ETAT ACTUEL DU MODULE ')                                      #F
  215 FORMAT(4X,'-- NOMBRE DE DL PAR NOEUD ?')                          #F
  220 FORMAT(4X,'-- Y A T''IL DES CONDITIONS AUX LIMITES FORCEES (OUI-NO#F
     &N) ?')                                                            #F
  330 FORMAT(4X,'-- DIMENSION DE L''ESPACE  (NDIM) ?')                  #F
  340 FORMAT(4X,'-- NOMBRE TOTAL DE SOUS-DOMAINES  (NDSD) ? ')          #F
  350 FORMAT(4X,'-- NATURE DU PROBLEME ?',/,                            #F
     &       10X,' NOTEL>0   ISOTROPE',/,                               #F
     &       10X,' NOTEL=1   CONTRAINTES PLANES ',/,                    #F
     &       10X,' NOTEL=2   DEFORMATIONS PLANES ',/,                   #F
     &       10X,' NOTEL<0   ANISOTROPE ' )                             #F
  360 FORMAT(4X,'-- CRITERE DE PLASTICITE,IOPLAS=1 VON MISES',          #F
     &          ' ,=2 DRUCKER-PRAGER  ? ')                              #F
  370 FORMAT(4X,'-- SEUIL DE PLASTICITE ,SIGMAY(REEL D.P.) ? ')         #F
  380 FORMAT(4X,'-- DONNER LA CONSTANTE DE COHESION(C) ET L''ANGLE ',   #F
     &          'DE FRICTION(PHI),REELS D.P. ')                         #F
  390 FORMAT(4X,'-- DESCRIPTION DU SOUS DOMAINE NO ',I4)                #F
  400 FORMAT(4X,'-- DONNER E(MODULE D''YOUNG) ET NU(COEF. DE POISSON) ',#F
     &          ' REELS D.P.  ')                                        #F
  405 FORMAT(4X,'-- COMPOSANTES DU TENSEUR D''ELASTICITE TENSEL(I,J)?', #F
     &             '(DANS L''ORDRE,CF BROCHURE',/,7X,'ELAPLA)')         #F
  410 FORMAT(4X,'-- CHOIX DE L''ALGORITHME ?,  (NALG)',/,               #F
     &       10X,' 1  ALG. DE BERMUDEZ-VIANO AVEC OMEGA=0.8 RHO=0.8 ',/ #F
     &      ,10X,' 2  ALG. DE B. MERCIER AVEC LAMBDA=1.75  ',/,         #F
     &       10X,' 3  ALG. BERMUDEZ-VIANO ,PARAMETRES A DONNER ',/,     #F
     &       10X,' 4  ALG. MERCIER  ,PARAMETRES A DONNER ')             #F
  420 FORMAT(4X,'-- DONNER LAMBDA (REEL D.P.) 0.5<=DLAMDA<=3.  ')       #F
  430 FORMAT(4X,'-- DONNER OMEGA ET RHO (REELS D.P.) ',/,               #F
     &       10X,'  0.<OMEGA<=1. ',/,                                   #F
     &       10X,' 0.5<=RHO<1. ')                                       #F
  440 FORMAT(4X,'-- NOMBRE MAXIMUM D''ITERATIONS ?  ')                  #F
  500 FORMAT(12I6)                                                      #F
  520 FORMAT(1X,A,/,I6)                                                 #F
  530 FORMAT(1X,5(1X,G15.8))                                            #F
  540 FORMAT(   4(1X,D15.8))                                            #F
  550 FORMAT(1X,I6,1X,I6,5X,A4)                                         #F
  610 FORMAT(4X,'-- Y A T''IL DES TABLEAUX A ASSOCIER  (OUI-NON) ?')    #F
  620 FORMAT(4X,'-- NOMBRE DE TABLEAUX A ASSOCIER A LA SD TAES ?')      #F
  630 FORMAT(4X,'--VOULEZ-VOUS SORTIR LES DEPLACEMENTS? ( OUI-NON)')    #F
C
      END
