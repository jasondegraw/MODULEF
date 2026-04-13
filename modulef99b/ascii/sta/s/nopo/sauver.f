      SUBROUTINE SAUVER(M,NOMSDS,NFSDS,NIVSDS,NTAB,NTCOU,NIVOLD,NCOMMO,
     +                  LCOMMO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : - SAUVEGARDE SUR LE FICHIER NFSDS NON NUL DE LA S.D.S DE NOM
C ---   NOMSDS ET DE NIVEAU NIVSDS  (  NFSDS .NE. 0 )
C  IN :
C  --
C  M      : SUPER-TABLEAU
C  NOMSDS : NOM DE LA S.D.
C  NFSDS  : NUMERO DE SUPPORT
C  NIVSDS : NIVEAU DE LA S.D.
C  NTAB   : TABLEAU(X) ASSOCIE(S) PAR L'UTILISATEUR
C  NTCOU  : INDICATEUR DE SAUVEGARDE DES COURBES ASSOCIEES
C           NTCOU = 0 RIEN , = 1,2   SAUVER A PARTIR DE NFIC
C  NIVOLD : NE SERT PAS ( PLUS !! )
C  NFIC   : FICHIER CONTENANT CES COURBES ( DANS FOTASD )
C  NCOMMO : TABLEAU DU COMMON ASSOCIE
C  LCOMMO : SA LONGUEUR
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: PL. GEORGE INRIA 1986
C  .....................................................................
      CHARACTER*4 CHAR4,NOMSDS
      DIMENSION M(*),NCOMMO(LCOMMO)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
C
  100 FORMAT(/' %% ERREUR SAUVER : LA S.D. NOPO DE NIVEAU ',I6,         #F
     +        ' N''EXISTE PAS '/)                                       #F
  110 FORMAT(/' %% ERREUR SAUVER : LA S.D. NOPO DE NIVEAU ',I6,         #F
     +        ' N''EXISTE PAS '/                                        #F
     +        '    VOUS L''AVEZ TUEE TROP TOT ')                        #F
C
C 100 FORMAT(/' %% ERROR SAUVER : THE D.S. NOPO OF LEVEL ',I6,          #GB
C    +        ' DOESN''T EXIST '/)                                      #GB
C 110 FORMAT(/' %% ERROR SAUVER : THE D.S. NOPO OF LEVEL ',I6,          #GB
C    +        ' DOESN''T EXIST '/                                       #GB
C    +        '    YOU HAVE KILL IT TOO EARLIER ')                      #GB
C
      NMOSDS = 0
C      IMPRE  = IINFO('BAVARD')
C
C    SAUVEGARDE DEMANDEE SUR LE FICHIER NFSDS
C    ----------------------------------------
C    TROUVER DANS M LE COMMON
C    ------------------------
      NCSDS = INCANO(NOMSDS,NIVSDS,3)
      NCSDS = INCAPA(CHAR4(NCSDS),'%',4)
      CALL TROUVE(NTYP,CHAR4(NCSDS),IACSDS,LNCSDS,N,M)
      IF ( IACSDS .LE. 0 ) THEN
         WRITE (IMPRIM,100) NIVSDS
         STOP
      END IF
C
C     TABLEAU(X) ASSOCIE(S) , DONNEE(S) A LA MAIN
C     -------------------------------------------
      IF ( NTAB .NE. 0 ) THEN
         IA0   = M(IACSDS+2)
         NOM1  = M(IACSDS+4)
         IA1   = M(IACSDS+5)
         LTAB1 = M(IACSDS+6)
         NTABOL = M(IA0+31)
         NTABNE = NTABOL + NTAB
         CALL COTASD(M,NTAB,NTABNE,NOM1,IA1,LTAB1)
         M(IACSDS+4) = NOM1
         M(IACSDS+5) = IA1
         M(IACSDS+6) = LTAB1
         M(IA0+31) = NTABNE
      END IF
C
C     SAUVER LES COURBES ( NOUVELLES ) DANS LA FIN DES TABLEAUX ASSOCIES
C     ------------------------------------------------------------------
      IF ( NTCOU .NE. 0 ) THEN
         IA0   = M(IACSDS+2)
         NOM1  = M(IACSDS+4)
         IA1   = M(IACSDS+5)
         LTAB1 = M(IACSDS+6)
         NTABOL = M(IA0+31)
         NTABNE = 0
         CALL FOTASD(M,NIVSDS,NTABNE,NOM1,IA1,LTAB1)
         M(IACSDS+4) = NOM1
         M(IACSDS+5) = IA1
         M(IACSDS+6) = LTAB1
         M(IA0+31) = NTABNE + NTABOL
      END IF
      CALL TRTATA(M(IACSDS),NCOMMO,LNCSDS)
      CALL SDECRI(M,NFSDS,NOMSDS,NCOMMO,LCOMMO,NMOSDS)
C
C    SAUVEGARDE DU COMMON//NCOMMO(LCOMMO) DANS LE TABLEAU
C    DE NOM NCSDS ET D ADRESSE IACSDS DANS M
C    ----------------------------------------------------
      CALL SAUCSD(M,NOMSDS,NIVSDS,NCOMMO,LCOMMO,NCSDS,IACSDS)
C
C    REMARQUE:LE NO DU DERNIER ENREGISTREMENT ECRIT EST CELUI ACTUEL.
C    TOUTE MISE A JOUR EST A FAIRE DANS NCOMMO(1).
C    ----------------------------------------------------------------
      END
