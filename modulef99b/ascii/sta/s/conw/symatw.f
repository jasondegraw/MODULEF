      SUBROUTINE SYMATW(M,XM,DM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES MATRICES DE MASSE ET DE RAIDEUR ASSOCIEES AU
C ---  PROBLEME DE SYNTHESE MODALE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE : LES VECTEURS PROPRES DE COUPLAGE STOCKES DANS LES S.D B
C ------   DE NOM  NOMG.BI.0001, ...
C          LES VECTEURS PROPRES DE CHAQUE SOUS DOMAINE STOCKES DANS LES
C          S.D B DE NOM  NOMG.BF.0001, ....
C          LES MATRICES DE MASSE SUR CHAQUE SOUS DOMAINE POUR LE CALCUL
C          DES PRODUIT SCALAIRE STOCKES DANS UNE SD MUA DE NOM
C          NOMG.MUAM.0001,  ...
C DONNEES : NOM GENERIQUE                       -- NOMG
C -------   NOM DE LA SD MATRICE DE RAIDEUR     -- NOMUAK
C           NOM DE LA SD MATRICE DE MASSE       -- NOMUAM
C           NOMBRE DE SOUS DOMAINES             -- NDSD
C           POUR CHAQUE SOUS DOMAINE  LE NOMBRE DE VECTEUR PROPRES
C           A PRENDRE EN COMPTE                 -- NN(1,..,NDSD)
C           LE NOMBRE DE MODES DE COUPLAGE      -- NGAM
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FREDERIC D HENNEZEL INRIA 1991
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NBRESD = 16)
      CHARACTER*80 NOMFIC,NOMUAM,NOMUAK,NOBF,NOBI,NOMSD*4,NOMUAE
      CHARACTER NOMG*72,NOMFSD*80,NUMALP*1
      CHARACTER*4 CHAR4,NOMTAB
      DOUBLE PRECISION DM,DCOEF,DDOT,PI
      DIMENSION NZB(16),NZMUA(19),XM(*),NN(NBRESD),M(*),DM(*)
      DIMENSION NFBF(NBRESD),NFBI(NBRESD),ICBI(NBRESD),ICBF(NBRESD)
      DIMENSION NFMUAE(NBRESD),ICMUAE(NBRESD)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES  ? ')            #F
C 140 FORMAT(' -- NAME OF DATA FILE  ? ')                               #GB
      IMPRIM = IINFO('I')
  20  WRITE (IMPRIM,140)
C
      PI = 4.* ATAN(1.)
C
C     LECTURE SUR NFDATA DES DONNEES
C     --------------------------
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT (NFDATA)
      CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 20
      REWIND NFDATA
      CALL LECTEU(NFDATA)
      CALL LIBCAR(NOMG)
      CALL LIBCAR(NOMUAK)
      CALL LIBCAR(NOMUAM)
      CALL LIBENT(NDSD)
      DO 345 I = 1 , NDSD
        CALL LIBENT(NN(I))
 345  CONTINUE
      CALL LIBENT(NNGAM)
C      NTDL = 0
C
      CALL TRUNIT (NFMUAK)
      CALL OUVRIS(NFMUAK,NOMUAK,'UNFORMATTED',0)
C
      CALL TRUNIT (NFMUAM)
      CALL OUVRIS(NFMUAM,NOMUAM,'UNFORMATTED',0)
C
      NOMSD  = 'MUAM'
      NOMUAE = NOMFSD(NOMG,NOMSD)
      JJMUAE  = INDEX(NOMUAE,' ')
C
      NOMSD  = 'BF  '
      NOBF = NOMFSD(NOMG,NOMSD)
      JJBF = INDEX(NOBF,' ')
C
      NOMSD  = 'BI  '
      NOBI = NOMFSD(NOMG,NOMSD)
      JJBI = INDEX(NOBI,' ')
C
      CALL READRE(1,':VEC',IAMBI,NDSD,M,N)
      CALL READRE(1,':NBL',IANBDL,NDSD+1,M,N)
      M(IANBDL) = 0
      CALL READRE(1,':NUI',IAVP,NDSD,M,I)
C
      DO 11 NDS = 1,NDSD
C
C MUA MASSE D ENTREE
C
         WRITE(NOMUAE(JJMUAE:JJMUAE+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFMUAE(NDS) )
         CALL OUVRIS(NFMUAE (NDS),NOMUAE,'UNFORMATTED',0)
         CALL SDREST(M,'MUA ',NFMUAE(NDS),NDS,NZMUA, 19,N1,ICMUAE(NDS))
         IAMUA5 = M(ICMUAE(NDS)+17)
      IF (NFMUAE(NDS).GT.0) READ(NFMUAE(NDS)) LE,(M(IAMUA5+I-1),I=1,LE)
C
         WRITE(NOBI(JJBI:JJBI+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFBI(NDS))
         CALL OUVRIS(NFBI(NDS),NOBI,'UNFORMATTED',0)
         CALL SDREST(M,'B   ',NFBI(NDS),NDS,NZB,16,N1,ICBI(NDS))
         NTY = M(M(ICBI(NDS)+8))
         CALL TYPMOT(NTY,NBREMO)
         NBDLI = M(M(ICBI(NDS)+8)+7)
         IF (NBDLI.LT.NNGAM) THEN
             PRINT*,'NNGAM EST TROP GRAND.'
             STOP
         ENDIF
         NBDLI = NNGAM
C
         LONG = NBDLI*NBREMO
         CALL READRE(NTY,':VPI',IAVPI,LONG,M,I)
         ITAB = M(M(ICBI(NDS)+5)+1)
         CALL TRTATA(M(ITAB),M(IAVPI),LONG)
C
         IAB4 = M(ICBI(NDS)+14)
         LB4  = M(ICBI(NDS)+15)
         NB4  = M(ICBI(NDS)+13)
         NBVA = M(M(ICBI(NDS)+8)+9)
         LONG = LB4*NBDLI
         CALL READRE(NTY,CHAR4(NB4),IAB4,LONG,M,I)
         NOMTAB = 'MB'//NUMALP(NDS)//'%'
         CALL READRE(NTY,NOMTAB,M(IAMBI+NDS-1),LONG,M,I)
         M(ICBI(NDS)+14) = IAB4
         M(ICBI(NDS)+15) = LB4
         DO 12 J = 1,NBDLI
          IA  = IAB4 + LB4*(J-1)
          IA2 = M(IAMBI+NDS-1) + LB4*(J-1)
          IF(NFBI(NDS) .GT. 0) READ(NFBI(NDS)) LE,(M(IA+I-1),I=1,LE)
C
C  STOKAGE DE MUAM*BI
C
          NCODST = M(M(ICMUAE(NDS)+8)+5)
          IMUAE4 = M(ICMUAE(NDS)+14)
          IMUAE5 = M(ICMUAE(NDS)+17)
          IF (NTY.EQ.2) THEN
            CALL APBEBR(NCODST,M(IMUAE4),M(IMUAE5),M(IA),1,NBVA,
     +                      M(IA2))
          ELSE
            CALL APBEBD(NCODST,M(IMUAE4),M(IMUAE5),M(IA),1,NBVA,
     +                      M(IA2))
          ENDIF
  12     CONTINUE
C
         WRITE(NOBF(JJBF:JJBF+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFBF(NDS))
         CALL OUVRIS(NFBF(NDS),NOBF,'UNFORMATTED',0)
         CALL SDREST(M,'B   ',NFBF(NDS),NDSD+NDS,NZB,16,N1,ICBF(NDS))
         NBDL = M(M(ICBF(NDS)+8)+7)
         IF (NBDL.LT.NN(NDS)) THEN
             PRINT*,'NN(',NDS,' EST TROP GAND.'
             STOP
         ENDIF
         NBDL = NN(NDS)
C
         LONG = NBDL*NBREMO
         NOMTAB = 'VP'//NUMALP(NDS)//'%'
         CALL READRE(NTY,NOMTAB,M(IAVP+NDS-1),LONG,M,I)
         ITAB = M(M(ICBF(NDS)+5)+1)
         CALL TRTATA(M(ITAB),M(M(IAVP+NDS-1)),LONG)
C
         M(IANBDL+NDS) = M(IANBDL+NDS-1) + NBDL
         IAB4 = M(ICBF(NDS)+14)
         LB4  = M(ICBF(NDS)+15)
         NB4  = M(ICBF(NDS)+13)
C         NBVA = M(M(ICBF(NDS)+8)+9)
         LONG = LB4*NBDL
         CALL READRE(NTY,CHAR4(NB4),IAB4,LONG,M,I)
         M(ICBF(NDS)+14) = IAB4
         M(ICBF(NDS)+15) = LB4
         DO 13 J = 1,NBDL
          IA = IAB4 + LB4*(J-1)
          IF(NFBF(NDS) .GT. 0) READ(NFBF(NDS)) LE,(M(IA+I-1),I=1,LE)
  13     CONTINUE
  11  CONTINUE
C
C TABLEAU DE TRAVAIL
C
C
      NTDL = M(IANBDL+NDSD) + NBDLI
      NTY = M(M(ICBF(1)+8))
      ND  = M(M(ICBF(1)+8)+8)
      CALL TYPMOT(NTY,NBREMO)
C
C INITIALISATION TABLEAU ZERO ET UN.
C
      NIMUAK = NDSD+1
      NIMUAM = NDSD+2
      NTBASD = 0
      CALL INICSD(M,'MUA ',NIMUAK,NZMUA,19,NCMUAS,ICMUAK)
      CALL SAUCSD(M,'MUA ',NIMUAK,NZMUA,19,NCMUAS,ICMUAK)
      LB0   = 32
      NB0   = NZMUA(2)
      CALL READRE(1,CHAR4(NB0),IAB0,LB0,M,I)
      M(ICMUAK+2) = IAB0
      M(ICMUAK+3) = LB0
      CALL INTAB0('MUA ',NIMUAK,NTBASD,M(IAB0))
C
      CALL INICSD(M,'MUA ',NIMUAM,NZMUA,19,NCMUAS,ICMUAM)
      CALL SAUCSD(M,'MUA ',NIMUAM,NZMUA,19,NCMUAS,ICMUAM)
      LB0   = 32
      NB0   = NZMUA(2)
      CALL READRE(1,CHAR4(NB0),IAB0,LB0,M,I)
      M(ICMUAM+2) = IAB0
      M(ICMUAM+3) = LB0
      CALL INTAB0('MUA ',NIMUAM,NTBASD,M(IAB0))
C
C TABLEAU DEUX
C
      LMUA2 = 12
      NMUA2 = M(ICMUAK+7)
      CALL READRE(1,CHAR4(NMUA2),IAMUA2,LMUA2,M,NRET)
      M(ICMUAK+8) = IAMUA2
      M(ICMUAK+9) = LMUA2
      M(IAMUA2)   = NTY
      M(IAMUA2 + 1 ) = 1
      M(IAMUA2 + 2 ) = NTDL
      M(IAMUA2 + 3 ) = NBREMO*NTDL*(NTDL+1)/2
      M(IAMUA2 + 4 ) = 1
      M(IAMUA2 + 5 ) = 1
      M(IAMUA2 + 6 ) = 0
      M(IAMUA2 + 7 ) = NTDL
      M(IAMUA2 + 8 ) = ND
      M(IAMUA2 + 9 ) = NTDL/ND
      M(IAMUA2 + 10) = NTDL
      M(IAMUA2 + 11) = 1
C
      LMUA2 = 12
      NMUA2 = M(ICMUAM+7)
      CALL READRE(1,CHAR4(NMUA2),IAMUA2,LMUA2,M,NRET)
      M(ICMUAM+8) = IAMUA2
      M(ICMUAM+9) = LMUA2
      M(IAMUA2)   = NTY
      M(IAMUA2 + 1 ) = 1
      M(IAMUA2 + 2 ) = NTDL
      M(IAMUA2 + 3 ) = NBREMO*NTDL*(NTDL+1)/2
      M(IAMUA2 + 4 ) = 1
      M(IAMUA2 + 5 ) = 1
      M(IAMUA2 + 6 ) = 0
      M(IAMUA2 + 7 ) = NTDL
      M(IAMUA2 + 8 ) = ND
      M(IAMUA2 + 9 ) = NTDL/ND
      M(IAMUA2 + 10) = NTDL
      M(IAMUA2 + 11) = 1
C
C CREATION DE MUA4
C
      LMUA4 = NTDL + 1
      NMUA4 = M(ICMUAK+13)
      CALL READRE(1,CHAR4(NMUA4),IAMUA4,LMUA4,M,NRET)
      M(ICMUAK+14) = IAMUA4
      M(ICMUAK+15) = LMUA4
      M(IAMUA4)    = 0
      DO 14 I = 1,NTDL
         M(IAMUA4+I) = M(IAMUA4+I-1) + I
 14   CONTINUE
C
      LMUA4 = NTDL + 1
      NMUA4 = M(ICMUAM+13)
      CALL READRE(1,CHAR4(NMUA4),IAMUA4,LMUA4,M,NRET)
      M(ICMUAM+14) = IAMUA4
      M(ICMUAM+15) = LMUA4
      M(IAMUA4)    = 0
      DO 15 I = 1,NTDL
         M(IAMUA4+I) = M(IAMUA4+I-1) + I
 15   CONTINUE
C
C CREATION DE MUA5 MATRICE DE MASSE
C
      LMUA5 = NBREMO*NTDL*(NTDL+1)/2
      NMUA5 = M(ICMUAM+16)
      CALL READRE(NTY,CHAR4(NMUA5),IAMUA5,LMUA5,M,NRET)
      M(ICMUAM+17) = IAMUA5
      M(ICMUAM+18) = LMUA5
C
C BLOC IDENTITE
C
      DO 21 NDS = 1,NDSD
C         NBDL = M(IANBDL+NDS) - M(IANBDL+NDS-1)
         DO 22 I = M(IANBDL+NDS-1)+1, M(IANBDL+NDS)
            IF (NTY.EQ.2) THEN
              XM(IAMUA5+M(IAMUA4+I)-1) = 1.
            ELSE
              DM((IAMUA5-1)/2+M(IAMUA4+I)) = 1.
            ENDIF
  22     CONTINUE
  21  CONTINUE
C
C PRODUITS EXTERIEURS
C
      NBF = NTDL-NBDLI
      DO 23 I = 1,NBDLI
         DO 24 NDS = 1,NDSD
            NBDL = M(IANBDL+NDS) - M(IANBDL+NDS-1)
            NBSD = M(IANBDL+NDS-1)
            NBVA = M(M(ICBI(NDS)+8)+9)
            LONG = NBVA*NBREMO
            IA2 = M(ICBF(NDS)+14)
            IA1 = M(IAMBI+NDS-1) + LONG*(I-1)
C            NCODST = M(M(ICMUAE(NDS)+8)+5)
C            IMUAE4 = M(ICMUAE(NDS)+14)
C            IMUAE5 = M(ICMUAE(NDS)+17)
            DO 25 J = 1,NBDL
               MUA4 = M(IAMUA4+NBF+I-1)+NBSD+J
               IF (NTY.EQ.2) THEN
                 COEF = SDOT(NBVA,M(IA1),1,M(IA2),1)
                 XM(IAMUA5+MUA4-1) = COEF
               ELSE
                 DCOEF = DDOT(NBVA,M(IA1),1,M(IA2),1)
                 DM((IAMUA5-1)/2+MUA4) = DCOEF
               ENDIF
               IA2 = IA2 + LONG
  25        CONTINUE
  24     CONTINUE
  23  CONTINUE
C
C PRODUIT BLOC INTERFACES
C
      DO 35 I=1,NBDLI
         DO 26 J=1,I
            MUA4 = M(IAMUA4+NBF+I-1)+NBF+J
            IF (NTY.EQ.2) THEN
              COEF = 0.
            ELSE
              DCOEF = 0.
            ENDIF
            DO 27 NDS = 1,NDSD
C               NCODST = M(M(ICMUAE(NDS)+8)+5)
C               IMUAE4 = M(ICMUAE(NDS)+14)
C               IMUAE5 = M(ICMUAE(NDS)+17)
               NBVA = M(M(ICBI(NDS)+8)+9)
               LONG = NBVA*NBREMO
               IA1 = M(IAMBI+NDS-1)  + LONG*(I-1)
               IA2 = M(ICBI(NDS)+14) + LONG*(J-1)
               IF (NTY.EQ.2) THEN
                  COEF = COEF + SDOT(NBVA,M(IA1),1,M(IA2),1)
               ELSE
                  DCOEF = DCOEF + DDOT(NBVA,M(IA1),1,M(IA2),1)
               ENDIF
  27        CONTINUE
          IF (NTY.EQ.2) THEN
            XM(IAMUA5+MUA4-1) = COEF
          ELSE
            DM((IAMUA5-1)/2+MUA4) = DCOEF
          ENDIF
  26     CONTINUE
  35  CONTINUE
C
C    CREATION DE MUA5 MATRICER DE RAIDEUR
C
      LMUA5 = NBREMO*NTDL*(NTDL+1)/2
      NMUA5 = M(ICMUAK+16)
      CALL READRE(NTY,CHAR4(NMUA5),IAMUA5,LMUA5,M,NRET)
      M(ICMUAK+17) = IAMUA5
      M(ICMUAK+18) = LMUA5
C
C BLOC MODES A INTERFACE FIXE
C
      DO 28 NDS = 1,NDSD
         NBDL = M(IANBDL+NDS) - M(IANBDL+NDS-1)
         DO 29 I = 1 , NBDL
           IF (NTY.EQ.2) THEN
              COEF = XM(M(IAVP+NDS-1)+I-1)
              COEF = 4*PI*PI*COEF*COEF
              II = I + M(IANBDL+NDS-1)
              XM(IAMUA5+M(IAMUA4+II)-1) = COEF
           ELSE
              DCOEF = DM((M(IAVP+NDS-1)-1)/2+I)
              DCOEF = 4*PI*PI*DCOEF*DCOEF
              II = I + M(IANBDL+NDS-1)
              DM((IAMUA5-1)/2+M(IAMUA4+II)) = DCOEF
           ENDIF
  29     CONTINUE
  28  CONTINUE
C
C BLOC MODES STATIQUES
C
      DO 30 I = 1,NBDLI
           IF (NTY.EQ.2) THEN
             COEF = XM(IAVPI+I-1)
             COEF = 4*PI*PI*COEF*COEF
             II = I + NBF
             XM(IAMUA5+M(IAMUA4+II)-1) = COEF
           ELSE
             DCOEF = DM((IAVPI-1)/2+I)
             DCOEF = 4*PI*PI*DCOEF*DCOEF
             II = I + NBF
             DM((IAMUA5-1)/2+M(IAMUA4+II)) = DCOEF
           ENDIF
  30  CONTINUE
C
C SAUVEGARDE DES DEUX MATRICES
C
         CALL SDSAUV(M,'MUA ',NFMUAK,NIMUAK,M(ICMUAK),19,NCMUA,
     &                ICMUAK,IPT)
         IAMUA5 = M(ICMUAK+17)
         LMUA5  = M(ICMUAK+18)
         IF (NFMUAK.GT.0)
     &       WRITE(NFMUAK) LMUA5,(M(IAMUA5+I-1),I=1,LMUA5)
C
         CALL SDSAUV(M,'MUA ',NFMUAM,NIMUAM,M(ICMUAM),19,NCMUA,
     &                ICMUAM,IPT)
C
         IAMUA5 = M(ICMUAM+17)
         LMUA5  = M(ICMUAM+18)
         IF (NFMUAM.GT.0)
     &       WRITE(NFMUAM) LMUA5,(M(IAMUA5+I-1),I=1,LMUA5)
C
      END
