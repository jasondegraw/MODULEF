      SUBROUTINE COTAE(M,XM,DM,NFMAIL,NIMAIL,NFCOOR,NICOOR,
     +   IEAXI,GRABA,SECON,NFAUX,NFTAE,NITAE,RR,FONINT,EFFORT)
C *********************************************************************
C BUT : CONSTRUIRE LA S.D TAE QUI CONTIENT LES TABLEAUX ELEMENTAIRES
C ---   POUR UN PROBLEME D ELASTICITE NON LINEAIRE
C       CONSTRUIRE UN FICHIER AUXILIAIRE QUI CONTIENT:
C                            -RR,E1,NE,NNOD
C                            -NU
C                            -PHI
C                            -COOR
C .....................................................................
C  LES PARAMETRES :
C  --------------
C          M      : SUPER TABLEAU DE TRAVAIL
C          XM     : M EN REEL SIMPLE PRECISION
C          DM     : M EN DOUBLE PRECISION
C          NFMAIL : NO DE SUPPORT DE LA S.D MAIL
C          NIMAIL : NO DE NIVEAU DE LA S.D MAIL
C          NFCOOR : NO DE SUPPORT DE LA S.D COOR
C          NICOOR : NO DE NIVEAU DE LA S.D COOR
C          NNOD   : NOMBRE DE NOEUDS DE L ELEMNT UTILISE
C          NPOIN  : NOMBRE DE POINTS DE CALCUL DE LA PRESSION
C          IEAXI  : INDICATEUR 1 EN AXISYMETRIQUE SANS TORSION
C                              2 EN AXISYMETRIQUE AVEC TORSION
C                              0 SINON
C          GRABA  : SOUS-PROGRAMME EXTERNE DEPENDANT DE L ELEMENT
C                   CALCULE LES GRADIENTS DES FONCTIONS DE BASE
C          SECON  : SOUS-PROGRAMME EXTERNE DEPENDANT DE L ELEMENT
C                   CALCULE LE SECOND MEMBRE ELEMENTAIRE
C          NFAUX  : NUMERO DU FICHIER AUXILIAIRE
C          NFTAE  : NUMERO DE NIVEAU DE LA S.D TAE
C          NITAE  : NUMERO DE SUPPORT DE LA S.D TAE
C  DONNEES :
C  ------- E1     : E1(NDSD) COFFICIENT DU PREMIER INVARIANT DANS
C                   L'EXPRESSION DE L'ENERGIE DE DEFORMATTION ELASTIQUE
C          NBPRE  : NOMBRE DE NUMEROS DE REFERENCE SOUMIS A PRESSION
C          NOPRE  : NOPRE(NBPRE) LISTE DES NUMEROS DE REFERENCE
C  FONCTIONS UTILISATEUR :
C  ---------------------
C          EFFORT(I,J,X,Y,Z) I-EME COMPOSANTE DE L'EFFORT REFERENCE J
C                            OU SOUS-DOMAINE -J
C --------------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU  INRIA
C ----------------------------------------------------------------------
      EXTERNAL GRABA,SECON
      INTEGER NOPRE
      CHARACTER*4 CHAR4
      CHARACTER*80 KINFO
      DOUBLE PRECISION DM(*),EFFORT,RR,E1
      DIMENSION M(*),NZTAE(22),NZMAIL(67),X(27,3),XM(*),NOREF(26)
     +           ,NZCOOR(16),E1(24),NOPRE(15)
      LOGICAL FONINT
      EXTERNAL EFFORT
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/NUMTAE/NUFIC,NM1
      COMMON/DONTAE/NNOD,NPOIN,NGAUSS
      COMMON/TRAVAI/IM,LM,NOMTAB,NNN,ITOUT(1020)
      COMMON/TRAVA1/NTITRE(20),NDATE(2),NOMCRE(6),LONREE,IMPRE,
     +               IFILL(3)
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,  NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,  NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,  NTAE5,IATAE5,LTAE5,
     +                   NTAE6,IATAE6,LTAE6
      COMMON/ALMAIL/NEMAIL,NMAI0,IAMAI0,LMAI0, NMAI1,IAMAI1,LMAI1,
     +                     NMAI2,IAMAI2,LMAI2, NMAI3,IAMAI3,LMAI3,
     +                     NMAI4,IAMAI4,LMAI4, NMAI5,IAMAI5,LMAI5,
     +                     NMAI6,IAMAI6,LMAI6, NMAI7,IAMAI7,LMAI7,
     +                     NMAI8,IAMAI8,LMAI8, NMAI9,IAMAI9,LMAI9,
     +                     NMAIA,IAMAIA,LMAIA,  NMAIB,IAMAIB,LMAIB,
     +                     NMAIC,IAMAIC,LMAIC, NMAID,IAMAID,LMAID,
     +                     NMAIE,IAMAIE,LMAIE, NMAIF,IAMAIF,LMAIF,
     +                     NMAIG,IAMAIG,LMAIG, NMAIH,IAMAIH,LMAIH,
     +                     NMAII,IAMAII,LMAII, NMAIJ,IAMAIJ,LMAIJ,
     +                     NMAIK,IAMAIK,LMAIK, NMAIL,IAMAIL,LMAIL
      COMMON/ALCOOR/NECOOR,NCOO0,IACOO0,LCOO0, NCOO1,IACOO1,LCOO1,
     +                     NCOO2,IACOO2,LCOO2, NCOO3,IACOO3,LCOO3,
     +                     NCOO4,IACOO4,LCOO4
      EQUIVALENCE (NETAE,NZTAE(1)),(NEMAIL,NZMAIL(1))
     +            ,(NZCOOR(1),NECOOR)
  100 FORMAT(1X,72('&')/' MODULE COTAE : ',20A4)
  101 FORMAT(1X,' FIN NORMALE DU MODULE COTAE'/1X,72('&'))
C
      NUFIC = NFTAE
      IF(IMPRE.NE.0)WRITE (IMPRIM,100) NTITRE
C     ---------------------------------------
C     ---   CALCULS EN DOUBLE PRECISION   ---
C     ---------------------------------------
      NTY   = IINFO('REEL2')
      CALL TYPMOT(NTY,NBREMO)
C
C     ADRESSER ET LIRE LA S.D E MAIL
C     ------------------------------
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,
     +            NCMAIL,ICMAIL)
      CALL SDREST(M,'COOR',NFCOOR,NICOOR,NZCOOR,16,
     +            NCCOOR,ICCOOR)
      IF(NFCOOR.GT.0)READ(NFCOOR) LE,(M(IACOO4+I-1),I=1,LE)
C     INITIALISATIONS
C     ----------------
C                     NDIME = DIMENSION DU DOMAINE
C                     NDIM  = NOMBRE DE VARIABLES
      NCOD   = M(IAMAIB+3)- 400000
      NRECH  = 3
      CALL DOBELN(M,I1,I1,NCOD,NRECH)
      NDIME   = M(IAMAI2)
      IF (IEAXI.EQ.0) THEN
           NDIM = NDIME
      ELSE
           NDIM=NDIME+1
      END IF
      NNOMAX = NNOD
      NTACE  = 2+NDIM-NDIME
      NDSD   = M(IAMAI3+3)
      CALL LECTUT(NTY,E1,NDSD*NBREMO)
      CALL LIBENT(NBPRE)
      IF(NBPRE .NE. 0) CALL LECTUT(1,NOPRE,NBPRE)
C
C     CONSTRUIRE LES S.D.S TAE
C     ------------------------
      CALL INICSD(M,'TAE ',NITAE,NZTAE,22,NCTAE,ICTAE)
C
C     TABLEAU TAE0
C
      LTAE0 = MAX0(LTAE0,32)
      CALL READRE(1,CHAR4(NTAE0),IATAE0,LTAE0,M,N)
      CALL INTAB0('TAE ',NITAE,0,M(IATAE0))
C
C     TABLEAU TAE2
C
      LTAE2 = MAX0(16,LTAE2)
      CALL READRE(1,CHAR4(NTAE2),IATAE2,LTAE2,M,N)
C
      NE  = M(IAMAI3)
      NOE = M(IAMAI3+1)
C
      M(IATAE2)    = NE
      M(IATAE2+1)  = NOE
      M(IATAE2+2)  = NTACE
      M(IATAE2+3)  = NNOMAX
      M(IATAE2+4)  = 1
      M(IATAE2+5)  = 1
      M(IATAE2+6)  = 1
      M(IATAE2+7)  = NNOMAX
      M(IATAE2+8)  = 2
      M(IATAE2+9)  = 0
      M(IATAE2+10) = 0
      M(IATAE2+11) = 0
      M(IATAE2+12) = 1
      M(IATAE2+13) = NTACE
      M(IATAE2+14) = 0
      M(IATAE2+15) = 0
C
C     TABLEAU TAE3
C
      L = 1+NNOMAX
      LTAE3 = MAX0(L,LTAE3)
      CALL READRE(1,CHAR4(NTAE3),IATAE3,LTAE3,M,N)
      M(IATAE3)=NNOMAX
      DO 1 I=1,NNOMAX
           M(IATAE3+I)=1
    1 CONTINUE
C
C     TABLEAU TAE4
C
      L=4*NTACE
      LTAE4=MAX0(LTAE4,L)
      CALL READRE(1,CHAR4(NTAE4),IATAE4,LTAE4,M,N)
      NMMAS1 = NNOD*(NNOD+1)/2*NBREMO
      NM1    = NMMAS1/NBREMO
      NMMAS2 = NNOD*NBREMO*NDIM
      NM2    = NNOD*NDIM
C
      M(IATAE4)   = NMMAS1
      M(IATAE4+1) = NTY
      M(IATAE4+2) = 1
      M(IATAE4+3) = 1
      IF(IEAXI.GE.1)CALL TRTATA(M(IATAE4),M(IATAE4+4),4)
C
           IAD      = IATAE4+4*(1+NDIM-NDIME)
           M(IAD)   = NMMAS2
           M(IAD+1) = NTY
           M(IAD+2) = 2
           M(IAD+3) = -1
C     TABLEAU TAE5
C
      L = NNOMAX+2
      LTAE5 = MAX0(L,LTAE5)
      CALL READRE(1,CHAR4(NTAE5),IATAE5,LTAE5,M,N)
C
C     TABLEAU TAE6
C
      L = NMMAS1
C     DANS LE CAS AXISYMETRIQUE LE CALCUL DES SECONDS MEMBRES DEMANDE
C     LES MATRICES EN Z ET R
      LTAE6 = MAX0(L,LTAE6-2)+2
      LTAE6 = MAX(LTAE6,NMMAS2)
      CALL READRE(NTY,CHAR4(NTAE6),IATAE6,LTAE6,M,N)
C
C     UN TABLEAU AUXILIAIRE POUR LE SECOND MEMBRE
C
      IABB = 0
      LBB = NMMAS2
      NBB = ICHAR4(':BSE')
      CALL READRE(NTY,CHAR4(NBB),IABB,LBB,M,N)
C
C     SAUVEGARDER LES PREMIERS TABLEAUX
C     ---------------------------------
      NMETA = 0
      CALL SDSAUV(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE,
     +            NMETA)
C
      LGAUSS       = NBREMO*NGAUSS
      LFGRD        = NBREMO*NDIM*NGAUSS*NNOD
      IAFGRD       = 0
      CALL READRE(NTY,'FGRD',IAFGRD,LFGRD,M,N)
      IAPOID       = 0
      CALL READRE(NTY,'POID',IAPOID,LGAUSS,M,N)
C
C     TABLEAUX DE TRAVAIL
C     ---------------------
       IANOSD = 0
       CALL READRE(1,'NOSD',IANOSD,NE,M,N)
       IAPHI = 0
       LPHI  = NNOD*NE*NPOIN*NBREMO*NDIM
       NPHI  = ICHAR4('PHI ')
       CALL READRE(NTY,CHAR4(NPHI),IAPHI,LPHI,M,N)
       I1PHI = IAPHI
C
       IANU = 0
       LNU = NE*NNOD
       NNU = ICHAR4('NU..')
       CALL READRE(1,CHAR4(NNU),IANU,LNU,M,N)
       IANU1 = IANU
C
       IADETC = 0
       NDETC = ICHAR4('DETC')
       LDETC = NBREMO*NE*NPOIN
       CALL READRE(NTY,CHAR4(NDETC),IADETC,LDETC,M,N)
       IADET = IADETC
C
       IASF = 0
       LSF = NBREMO*NNOD*NDIM
       NSF = ICHAR4('FSEC')
       CALL READRE(NTY,CHAR4(NSF),IASF,LSF,M,N)
       CALL MAXTAM(M,IAPRE,LPRE)
       CALL READRE(1,'PRE ',IAPRE,LPRE,M,N)
       M(IAPRE)   = 2
       M(IAPRE+1) = 0
C
C
C ---------------------------------------------------------------------
C          BOUCLE SUR LES ELEMENTS
C ----------------------------------------------------------------------
      REWIND NFAUX
      WRITE(NFAUX) NDSD,RR,(E1(I),I=1,NDSD),NE,NNOD,NOE,NPOIN,
     +             NGAUSS,NDIME,NTY
      LE12 = LGAUSS/NBREMO
      LE22 = LFGRD/NBREMO
      LGR1 = LFGRD + 1
      LGA1 = LGAUSS + 1
      NDS  = 1
      IA   = IAMAIL-1
      LDEP = NNOD*NPOIN*NBREMO*NDIM
      NCOPNP = M(IAMAI2+7)
      DO 2 NEL = 1,NE
           NMAE = M(IA+3)
           NDSDE = M(IA+4)
           M(IANOSD+NEL-1) = NDSDE
           NTYE = M(IA+2)
           NCGE = M(IAMAIC+NTYE-1)
C
C          MISE A ZERO DU TABLEAU DES ARETES
C
           DO 21 IF = 1,26
                 NOREF(IF) = 0
   21      CONTINUE
           IA = IA+6
C          ECRIRE LES NUMEROS DES NOEUDS
           L5 = NNOD+2
           WRITE(NFTAE) L5,NTYE,NNOD,(M(IA+K),K = 1,NNOD)
           CALL TRTATA(M(IA+1),M(IANU1),NNOD)
           IANU1 = IANU1+NNOD
           NETAE = NETAE+1
           IAN   = IA + 1
C          RECUPERER LES COORDONNES DES SOMMETS
           IF(NCOPNP.NE.1)IA = IA+M(IA)+1
           NPO = M(IA)
           DO 3 I = 1,NPO
                NUM = M(IA+I)
                IAC = IACOO4-1+NDIME*(NUM-1)
                DO 3 K = 1,NDIME
                     X(I,K) = XM(IAC+K)
    3      CONTINUE
           IF(NMAE.EQ.0)GO TO 987
           IAFR = IA+NPO+1
           NIN = 5
           CALL CARET(M,M(IAFR),NDIME,NIN,NOREF,LNREF,NCGE,MOT)
  987   CONTINUE
C
C          CALCUL DU GRADIENT
C          ------------------
           CALL GRABA(X(1,1),X(1,2),X(1,3),M(I1PHI),M(IADET),
     +                M(IAPOID),M(IAFGRD))
           WRITE(NFAUX) LGA1,LE12,(M(IAPOID+I-1), I=1,LGAUSS)
           WRITE(NFAUX) LGR1,LE22,(M(IAFGRD+I-1), I=1,LFGRD)
C
C          CALCUL DE LA MATRICE ELEMENTAIRE
C          --------------------------------
           CALL COFBI(M(IATAE6),RR*E1(NDSDE),E1(NDSDE),M(I1PHI),
     +                M(IADET),M(IAPOID),M(IAFGRD),NNOD,NDIM,
     +                NGAUSS,NPOIN)
C
           LE     =  NMMAS1+1
           WRITE(NFTAE) LE,NM1,(M(IATAE6+I-1),I = 1,NMMAS1)
           IF (IEAXI.NE.0) THEN
           CALL COFBI(M(IATAE6),RR*E1(NDSDE),E1(NDSDE),M(I1PHI),
     +                M(IADET),M(IAPOID),M(IAFGRD),NNOD,NDIME,
     +                NGAUSS,NPOIN)
C
           LE     =  NMMAS1+1
           WRITE(NFTAE) LE,NM1,(M(IATAE6+I-1),I = 1,NMMAS1)
           END IF
           I1PHI  =  I1PHI + LDEP
           IADET  =  IADET+NPOIN*NBREMO
C
C          LES SECONDS MEMBRES
C          -------------------
           CALL SECON(M,M(IASF),X(1,1),X(1,2),X(1,3),
     +        M(IABB),NOREF,M(IAN),M(IAPRE),NBPRE,NOPRE,FONINT,EFFORT)
C
C          ECRIRE LE SECOND MEMEBRE
C
           LE = NMMAS2+2
           WRITE(NFTAE)LE,NDS,NM2,(M(IABB+K-1),K = 1,NMMAS2)
           IA = IA+NPO+NMAE
    2 CONTINUE
C     REAJUSTER LA TAILLE DE PRE
      LPRE = M(IAPRE)
      CALL READRE(1,'PRE ',IAPRE,LPRE,M,N)
C              CALCUL DES COORDONNEES DES NOEUDS
      IF (NCOPNP . NE . 1) THEN
           NFMAI = 0
           NFCOO = 0
           NICOOS = NICOOR + 1
           NTCOOS = 0
           CALL CORNOE(M,NFMAI,NIMAIL,NFCOO,NICOOR,NFCOO,
     +                 NICOOS,NTCOOS)
           CALL INICSD(M,'COOR',NICOOS,NZCOOR,16,NCCOOR,ICCOOR)
      END IF
C
C     ECRIRE UN FICHIER AUXILIAIRE QUI CONTIENT PHI,DETC,NU
C     ----------------------------------------------------------
      WRITE(NFAUX) LNU,(M(IANU+I-1),I = 1,LNU)
      WRITE(NFAUX) LDETC,(M(IADETC+I-1),I = 1,LDETC)
      WRITE(NFAUX) LPHI,(M(IAPHI+I-1),I = 1,LPHI)
      WRITE(NFAUX) LCOO4,(M(IACOO4+I-1),I = 1,LCOO4)
      WRITE(NFAUX) NE,(M(IANOSD+I-1),I=1,NE)
      WRITE(NFAUX) LPRE,(M(IAPRE+I-1),I=1,LPRE)
      IF (IMPRE .NE. 0) WRITE(IMPRIM,101)
      END
