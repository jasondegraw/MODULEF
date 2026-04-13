      SUBROUTINE ASMAGC(M,NOT,NFAMAE,NIAMAE,NFTAE,NITAE,NFNDL1,NINDL1,
     +                  NFAMAS,NIAMAS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : ASSEMBLAGE DE LA MATRICE GLOBALE A PARTIR DES NE TABLEAUX NOT
C   ---   DE LA S.D.E. TAE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PARAMETRES D'ENTREE :
C   ---------------------
C   M       : SUPER-TABLEAU DE TRAVAIL
C   NOT     : NO DU TABLEAU A ASSEMBLER,ASSOCIE A CHAQUE ELEMENT
C   NF(NI)SD  : FICHIER ET NIVEAU DES SD AMAT TAE NDL1 AMAT (SORTIE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : X.DESROCHES  LABO ANALYSE NUMERIQUE PARIS 15/10/79
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZTAE(22),NZAMAT(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IFILL(3)
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LAMAT0,NAMAT1,IAMAT1,LAMAT1,
     +                     NAMAT2,IAMAT2,LAMAT2,NAMAT3,IAMAT3,LAMAT3,
     +                     NAMAT4,IAMAT4,LAMAT4,NAMAT5,IAMAT5,LAMAT5,
     +                     NAMAT6,IAMAT6,LAMAT6
      COMMON/ALTAE/NETAE,NTAE0,IATAE0,LTAE0,NTAE1,IATAE1,LTAE1,
     +                   NTAE2,IATAE2,LTAE2,NTAE3,IATAE3,LTAE3,
     +                   NTAE4,IATAE4,LTAE4,NTAE5,IATAE5,LTAE5,
     +                   NTAE6,IATAE6,LTAE6
      EQUIVALENCE (NETAE,NZTAE(1)),(NEAMAT,NZAMAT(1))
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,110) NOT,NFAMAE,NIAMAE,
     +                 NFTAE,NITAE,NFNDL1,NINDL1,NFAMAS,NIAMAS
C
C   MISE EN M.C. DE LA S.D.E. TAE
C
      IF ( NFTAE .LE. 0 ) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
      CALL SDREST(M,'TAE ',NFTAE,NITAE,NZTAE,22,NCTAE,ICTAE)
      NE    = M(IATAE2)
      NOE   = M(IATAE2+1)
      NTACE = M(IATAE2+2)
      NNOMAX= M(IATAE2+3)
      ND    = M(IATAE2+4)
      NDLMAX= M(IATAE2+5)
      NOE1  = NOE+1
C
C   ADRESSAGE DE LA S.D.E. NDL1
C
      NTDL = LRNDL1(NOE1,M,ND,NOE1,NFNDL1)
C
C   MISE EN M.C. DE LA S.D.E. AMAT
C
      CALL SDREST(M,'AMAT',NFAMAE,NIAMAE,NZAMAT,22,
     +            NCAMAE,ICAMAE)
      NCODSA = M(IAMAT2+5)
C
C     TEST DE COHERENCE DES DONNEES
C
      I = 4 * NOT + IATAE4 - 3
      NTYTA = M(I)
      CALL TYPMOT(NTYTA,NBREMO)
      NINDI = M(I+1)
      NCODE = M(I+2)
      NMNST = M(I-1)
      X   = FLOAT(NMNST/NBREMO)+0.2
      LOA = SQRT(X)
C **********************************************************************
      K = 1
      IF(NCODSA.LT.0) K = 2
      IF ( NINDI .NE. K .OR. NCODE.NE.NCODSA ) THEN
         WRITE (IMPRIM,130) NINDI,NCODE,NCODSA
         STOP
      END IF
C
C   COPIE DE LA S.D.E. AMAT EN S.D.S. AMAT SI NIVEAUX DIFFERENTS
C
      IF ( NIAMAE .NE. NIAMAS ) THEN
      CALL COPISD(M,'AMAT',6,NIAMAE,NCAMAE,ICAMAE,NIAMAS,NCAMAS,ICAMAS)
      CALL INICSD(M,'AMAT',NIAMAS,NZAMAT,22,NCAMAS,ICAMAS)
      ELSE
         NCAMAS = NCAMAE
         ICAMAS = ICAMAE
      END IF
C
C   ASSEMBLAGE DE LA MATRICE EN MEMOIRE CENTRALE
C
      I = NTDL
      IF(NCODSA.NE.0) I=M(IAMAT4+NTDL)
      LE = I * NBREMO
      LAMAT6=MAX0(LAMAT6,LE)
      CALL READRE(NTYTA,CHAR4(NAMAT6),IAMAT6,LAMAT6,M,I)
      IANODL=0
      CALL READRE(1,':NOD',IANODL,NDLMAX*NNOMAX,M,I)
C
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,140) NOT,NINDI,NCODE,NCODSA
C ---------------------------------------------------------------------
      IF (NTYTA .EQ. 2) THEN
         CALL ASGC1R(M(IATAE5),M(IATAE6),M(IATAE6),LOA,M(IAMAT4),
     +               M(IAMAT5),M(IANODL),NFTAE,NOT,NETAE,NE,NTDL,
     +               NCODSA,NTACE,M(IAMAT6))
      ELSE
         IF (NCODSA .LT. 0) THEN
             CALL ASGC1D(M(IATAE5),M(IATAE6+2),M(IATAE6+2),LOA,
     +                   M(IATAE6),M(IAMAT4),M(IAMAT5),M(IANODL),
     +                NFTAE,NOT,NETAE,NE,NTDL,NCODSA,NTACE,M(IAMAT6))
         ELSE
              CALL ASGC1D(M(IATAE5),M(IATAE6+2),M(IATAE6+2),LOA,
     +                   M(IATAE6+1),M(IAMAT4),M(IAMAT5),M(IANODL),
     +                NFTAE,NOT,NETAE,NE,NTDL,NCODSA,NTACE,M(IAMAT6))
         END IF
      END IF
C ---------------------------------------------------------------------
    3 CALL TUER(':NOD',M)
C
C   SAUVEGARDE DE LA S.D.S. AMAT
C
C      I=0     OPTIM
      M(IAMAT2 + 1)= NTYTA
      M(IAMAT2 + 8)= 1
      M(IAMAT2 + 9)= 0
      CALL SDSAUV(M,'AMAT',NFAMAS,NIAMAS,NZAMAT,22,NCAMAS,ICAMAS,
     +                     NMAMAT)
C
C   ECRITURE SUR FICHIER DE LA MATRICE ASSEMBLEE
C
      IF(NFAMAS.GT.0) WRITE(NFAMAS) LE,(M(IAMAT6-1+I),I=1,LE)
      NEAMAT = NEAMAT+1
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,150)
C
C 100 FORMAT(1X,78('&')/' MODULE ASMAGC : ',20A4)                       #GB
C 110 FORMAT(' ARRAY TAE TO ASSEMBLE          (NOT) : ',I6,/,           #GB
C    +       ' INPUT D.S. AMAT  (NFAMAT AND NIAMAT) : ',2I6,/,          #GB
C    +       ' INPUT D.S. TAE   (NFTAE  AND NITAE ) : ',2I6,/,          #GB
C    +       ' INPUT D.S. NDL1  (NFNDL1 AND NINDL1) : ',2I6,/,          #GB
C    +       ' OUTPUT D.S. AMAT (NFAMAT AND NIAMAT) : ',2I6,/)          #GB
C 120 FORMAT(/' %% ERROR ASMAGC : NFTAE MUST BE POSITIVE')              #GB
C 130 FORMAT(/' %% ERROR ASMAGC : NUMBER OF INDICES OF THE ',           #GB
C    +'ELEMENT ARRAY IN TAE ',I6,/,5X,' STORAGE CODE ',I6,/,            #GB
C    +5X,' PROCESSING CODE ',I6,/,                                      #GB
C    +20X,' THESE VALUES ARE INCOMPATIBLE'/)                            #GB
C 140 FORMAT(' ASSEMBLY OF ELEMENT ARRAY ',I4,' HAS ',I4,               #GB
C    +' INDEX(ES), OF STORAGE CODE ',I4,//,                             #GB
C    +' STORAGE CODE FOR THE GLOBAL MATRIX ',I6/)                       #GB
C 150 FORMAT(' END OF MODULE ASMAGC ',/,1X,78('&'))                     #GB
C
  100 FORMAT(1X,78('&')/' MODULE ASMAGC : ',20A4)                       #F
  110 FORMAT(' TABLEAU DE TAE A ASSEMBLER   (NOT) : ',I6,/,             #F
     +       ' S.D.E. AMAT     (NFAMAT ET NIAMAT) : ',2I6,/,            #F
     +       ' S.D.E. TAE      (NFTAE  ET NITAE ) : ',2I6,/,            #F
     +       ' S.D.E. NDL1     (NFNDL1 ET NINDL1) : ',2I6,/,            #F
     +       ' S.D.S. AMAT     (NFAMAT ET NIAMAT) : ',2I6,/)            #F
  120 FORMAT(/' %% ERREUR ASMAGC : NFTAE DOIT ETRE POSITIF')            #F
  130 FORMAT(/' %% ERREUR ASMAGC : NOMBRE D''INDICES DU TABLEAU ',      #F
     +'ELEMENTAIRE SUR TAE ',I6,/,5X,' CODE DE STOCKAGE ',I6,/,         #F
     +5X,' CODE DE TRAITEMENT ',I6,/,                                   #F
     +20X,' CES VALEURS SONT INCOMPATIBLES'/)                           #F
  140 FORMAT(' ASSEMBLAGE DU TABLEAU ELEMENTAIRE ',I4,' A ',I4,         #F
     +' INDICE(S),DE CODE DE STOCKAGE ',I4,//,                          #F
     +' CODE DE STOCKAGE DE LA MATRICE GLOBALE ',I6/)                   #F
  150 FORMAT(' FIN DU MODULE ASMAGC ',/,1X,78('&'))                     #F
C
      END
