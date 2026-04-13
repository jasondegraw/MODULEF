      SUBROUTINE AUTOMA(M,LIGNE,IACOOL,NMNOEL,INTER,
     +              COORP,NREFPC,NBPOIN,NUDSD,NBRLIG,
     +              LISTLI,NS1L,NBRNOE,NCOMP,NTACO,NPROPA,NBRINT,POIDS,
     +              NUMPIN,IOPTIN,NQUAD,ICHOIX,IMAX,NINOPO,
     +              NFNOCO,NINOCO,NFBCO,NIBCO)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : APPEL DE QUACOO, TRICOO, TRIFRO, TRIHER, CONOPO A PARTIR DES
C ---   LIGNES QUI DECRIVENT LES FRONTIERES DU SOUS DOMAINE
C PARAMETRES D ENTREE :
C --------------------
C     M      : TABLEAU DE TRAVAIL
C     LIGNE  : TABLEAU DESCRIPTIF DES LIGNES ( NOELIG ... NFRONT )
C     IACOOL : ADRESSE DES COORDONNEES DES POINTS DES LIGNES
C     NMNOEL : NOMBRE DE NOEUDS MAXIMUM D' UNE LIGNE
C     INTER  : NUMEROS DES POINTS CARACTERISTIQUES DES LIGNES
C     COORP  : LES COORDONNEES DES POINTS GROSSIERS (TRIHER)
C     NREFPC : NUMERO REFERENCE DES POINTS CARACTERISTIQUES DU MAILLAGE
C     NBPOIN : NOMBRE DE POINTS DE LA GEOMETRIE
C     NUDSD  : NUMERO DU SOUS DOMAINE
C     NBRLIG : NOMBRE DE LIGNES DU SOUS DOMAINE
C     LISTLI : LISTE DES NUMEROS DE LIGNE DU SOUS DOMAINE
C     NS1L   : NUMERO DU SENS DE TRAITEMENT DE LA PREMIERE LIGNE
C     NBRNOE : NOMBRE DE NOEUDS DU CONTOUR DE LA PARTIE A MAILLER
C     NCOMP  : NOMBRE DE COMPOSANTES DU CONTOUR (TRIHER-TRIFRO)
C     NTACO  : LES LIGNES DE CHAQUE COMPOSANTE  (TRIHER-TRIFRO)
C     NPROPA : PROPAGATION (TYPE ET COEFFICIENT) (TRIHER-TRIFRO)
C     NBRINT : NOMBRE DE POINTS INTERNES FIXES (TRIHER-TRIFRO)
C     POIDS  : POIDS DES POINTS INTERNES FOURNIS
C     NUMPIN : LES NUMEROS DE CES POINTS (TRIHER-TRIFRO)
C     IOPTIN : OPTION (PTS INTERNES ... ) (TRIHER-TRIFRO)
C     NQUAD  : POUR QUACOO SEULEMENT 1 => QUADRANGULATION
C                                    0 ET < 0 => TRIANGULATION
C     ICHOIX : CHOIX DE LA METHODE : 1 POUR QUACOO
C                                    2 POUR TRICOO
C                                    3 POUR TRIGEO
C                                    4 POUR TRIHER
C                                    6 POUR CONOPO ( CAS DES SEGMENTS )
C     IMAX   : NOMBRE DE NOEUDS D' UN DES COTES DU QUADRILATERE (QUACOO)
C     NINOPO : NUMERO DE NIVEAU DE LA S.D.S. NOPO
C     NFNOCO,NINOCO,NFBCO,NIBCO : NIVEAU ET NUMERO DE SUPPORT DES SD
c     NOPO ET B UTILISEE EN ENTREE D'UN MAILLAGE ADAPTATIF (TRIHER -
c     TRIFRO) 
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : PL GEORGE INRIA 1985
C .....................................................................
      LOGICAL COMPR
      DIMENSION M(*),LIGNE(5,*),LISTLI(*),NREFPC(*),NTACO(*),NUMPIN(*),
     +          COORP(*),POIDS(*),INTER(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTIDAN(28),LONREE,IMPRE,IFIL(3)
  100 FORMAT(' %%  ERREUR AUTOMA : POUR QUACOO LE NOMBRE DE POINTS SUR  #F
     +LE CONTOUR ',I6,' EST IMPAIR . A REVOIR ')                        #F
C 100 FORMAT(' %%  ERROR AUTOMA : FOR QUACOO THE NUMBER OF POINTS ON    #GB
C    +THE CONTOUR ',I6,' IS ODD. TO BE REVISED ')                       #GB
      NOPT = 1
      CALL TUERSD(M,'NOPO',NINOPO,NOPT)
C
C    ADRESSAGES DES TABLEAUX UTILES
C    ------------------------------
      GO TO (1,6,2,3,4,4),ICHOIX
C                                                QUACOO    -----------
    1 CONTINUE
      IERR  = 1
      JMAX  = NBRNOE - 2 * IMAX + 4
C                                                PARITE DE JJMAX    --
      IF ( JMAX - 2 * ( JMAX / 2 ) .EQ. 0 )  IERR = 0
      IF ( IERR .EQ. 0 ) GO TO 10
      WRITE (IMPRIM,100) NBRNOE
      STOP
   10 JJMAX = JMAX / 2
C
      LCOOR = 2 * NBRNOE
      LNOF  = NBRNOE + 1
      LNOFA = NBRNOE
      GO TO 5
C                                                TRIFRO    ----------
    2 CONTINUE
CPP+
      NBRNOE= NBRNOE + NBRLIG
CFINPP+
      LNOF   =  NBRNOE + 1
      LNOFA  =  NBRNOE
      CALL MAXTAM(M,IATEST,LMAX)
      LONG = NBRNOE + MAX(1,NBRINT)
      LMAX = LMAX - 10 * MAX(LONG,100)- 4*10000 
      NBPMAX = LMAX / 54
      LCOOR  =  2  * NBPMAX
      GO TO 5
C                                                TRIHER    ----------
    3 CONTINUE
CPP+
      NBRNOE= NBRNOE + NBRLIG
CFINPP+
      LNOF   =  NBRNOE + 1
      LNOFA  =  NBRNOE
      MAXCHA = 7
      CALL MAXTAM(M,IATEST,LMAX)
      LONG = NBRNOE + MAX(1,NBRINT)
      LMAX = LMAX - 10 * MAX(LONG,100)
      NBPMAX = LMAX / 36
      NBPMAX = LMAX / (54 + MAXCHA)
      LCOOR  =  2  * NBPMAX
      GO TO 5
C                                                BARR      ----------
    4 CONTINUE
      NP = NBRNOE + 2
      NE = NBRNOE + 2
      LCOOR = 2 * NP
      LNOF  = NP + 1
      LNOFA = 2 * NE
      GO TO 5
C                                               TRICOO     ----------
    6 CONTINUE
      LCOOR = 2 * NBRNOE
      LNOF  = NBRNOE + 1
      LNOFA = NBRNOE
      IMAX  = 1 + NBRNOE / 3
    5 CONTINUE
C                                                          COOR  ----
      IACOOR = 0
      CALL READRE(2,':COR',IACOOR,LCOOR,M,IRET)
C                                                          NOFS  ----
      IANOF  = 0
      IANOFA = 0
      LNOF   = LNOF + NBRINT
      CALL READRE(1,':NOF',IANOF,LNOF,M,IRET)
      IF ( LNOFA .NE. 0 ) THEN
C                                                          NOFA  ----
         CALL READRE(1,':OFA',IANOFA,LNOFA,M,IRET)
      END IF
C
      IF ( ICHOIX .NE. 4  .AND.  ICHOIX .NE. 3 ) THEN  
C        DECALAGE DANS INTER ( 1 DEPART NORMAL )
         IDEC = 1 
         CALL AUTOM1(ICHOIX,LIGNE,M(IACOOL),NMNOEL,INTER,IDEC,
     +               NREFPC,NBRLIG,LISTLI,
     +               NS1L,NBRNOE,M(IANOF),M(IANOFA),M(IACOOR),COMPR)
      ELSE
         CALL READRE(1,':ARE',IAFRO,2*NBRNOE,M,IRET)
         CALL READRE(1,':PPO',IAPNT,NBPOIN,M,IRET)
         CALL AUTOM2(LIGNE,M(IACOOL),NMNOEL,INTER,
     +               COORP,NREFPC,NBPOIN,NBRLIG,LISTLI,
     +               NCOMP,NTACO,NBRNOE,NBRINT,NUMPIN,M(IANOF),
     +               M(IANOFA),M(IACOOR),M(IAFRO),LFRON,M(IAPNT))
      END IF
      NFNOPO = 0
C
      GO TO (34,38,35,36,37,37),ICHOIX

C    APPEL DE QUACOO -------------------------------------------------
   34 CALL QUACOO(M,M,IMAX,JJMAX,NQUAD,M(IACOOR),M(IANOF),M(IANOFA),
     +            NUDSD,NFNOPO,NINOPO)
      CALL TUER(':COR',M)
      CALL TUER(':OFA',M)
      CALL TUER(':NOF',M)
      RETURN

C    APPEL DE TRIFRO -------------------------------------------------
   35 CALL TRIFRO(M,M,M,M,M(IACOOR),IACOOR,M(IANOF),M(IANOFA),
     +            NBPMAX,NBRNOE,IOPTIN,NPROPA,NUMPIN,
     +            NBRINT,POIDS,NUDSD,MAXCHA,M(IAFRO),LFRON,
     +            NFNOCO,NINOCO,NFBCO,NIBCO,NFNOPO,NINOPO)
CM,M,M,M,M(IACOOR),IACOOR,NREFPC,M(IANOF),M(IANOFA),
C     +            NBPMAX,NBRNOE,NCOMP,NTACO,IOPTIN,NPROPA,NUMPIN,
C     +            NBRINT,POIDS,NUDSD, 
C     +            NFNOCO,NINOCO,NFBCO,NIBCO,NFNOPO,NINOPO)
      CALL TUER(':COR',M)
      CALL TUER(':NOF',M)
      CALL TUER(':OFA',M)
      CALL TUER(':ARE',M)
      CALL TUER(':PPO',M)
      RETURN

C    APPEL DE TRIHER  ------------------------------------------------
 36   CALL TRIHER(M,M,M,M,M(IACOOR),IACOOR,M(IANOF),M(IANOFA),
     +            NBPMAX,NBRNOE,IOPTIN,NPROPA,NUMPIN,
     +            NBRINT,POIDS,NUDSD,MAXCHA,M(IAFRO),LFRON,
     +            NFNOCO,NINOCO,NFBCO,NIBCO,NFNOPO,NINOPO)
      CALL TUER(':COR',M)
      CALL TUER(':NOF',M)
      CALL TUER(':OFA',M)
      CALL TUER(':ARE',M)
      CALL TUER(':PPO',M)
      RETURN

C    APPEL DE CONOPO -------------------------------------------------
   37 CONTINUE
      NDIM = 2
      IZ   = 0
C
      NP = NBRNOE
      IF ( COMPR ) THEN
         NE = NBRNOE
      ELSE
         NE = NBRNOE - 1
      END IF
C                                                          DESC  ----
      IADESC = 0
      LDES   = 4 * NE
      CALL READRE(1,':DES',IADESC,LDES,M,IRET)
C
      DO 371 J=1,NE
         IA1 = IADESC + 4*J - 4
         M( IA1     ) = 2
         M( IA1 + 1 ) = NUDSD
         M( IA1 + 2 ) = J
         M( IA1 + 3 ) = J + 1
  371 CONTINUE
      DO 372 J=1,NE
         IA2 = IANOFA + 2*J - 2
         M( IA2     ) = M( IANOF + J - 1 )
         M( IA2 + 1 ) = M( IANOF + J     )
  372 CONTINUE
      IF ( COMPR ) THEN
         M( IA1 + 3 ) = 1
      END IF
      CALL CONOPO(M,M,NDIM,NE,NP,IADESC,IANOFA,IZ,IZ,IACOOR,NFNOPO,
     +            NINOPO)
      CALL TUER(':DES',M)
      CALL TUER(':COR',M)
      CALL TUER(':NOF',M)
      CALL TUER(':OFA',M)
      RETURN

C    APPEL DE TRICOO ---------------------------------------------
   38 CALL TRICOO(M,M,IMAX,M(IACOOR),M(IANOF),M(IANOFA),
     +            NUDSD,NFNOPO,NINOPO)
      CALL TUER(':COR',M)
      CALL TUER(':NOF',M)
      CALL TUER(':OFA',M)
      END
