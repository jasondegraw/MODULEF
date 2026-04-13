      SUBROUTINE COSDB(M,NVEC,U,V,LUV,ND,NFB,NIB,NTAB)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  UTILITAIRE COSDB : CREER UNE SD B A PARTIR DE UN OU DEUX VECTEURS
C  ----------------
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  CETTE STRUCTURE SERA EXPLOITEE LORS DE LA RESOLUTION DE PROBLEME :
C       -  EVOLUTIF . ( SIMPLE PRECISION )
C             NVEC = 1  ELLE CONTIENT LA VALEUR INITIALE
C             NVEC = 2  ELLE CONTIENT LES 2 VALEURS INITIALES
C             VOIR NOTICE SPECIALISEE ET NOTICE PB EVOLUTIFS
C       - EN ELASTICITE . ( DOUBLE PRECISION )
C       - AILLEURS . NVEC QUELCONQUE
C  PARAMETRES :
C  ----------
C  M             : SUPER TABLEAU
C  NVEC          : NOMBRE DE VECTEURS (1 OU 2 OU ..)
C                  SI NVEC > 0  SIMPLE PRECISION, NVEC < 0 DOUBLE P.
C  U , V         : VECTEURS DONNES
C  LUV           : LONGUEUR DE U ET DE V . ( NOMBRE DE MOTS )
C  ND            : NBRE DE DL PAR NOEUD (S'IL EST CONSTANT), -NOE SINON
C  NFB,NIB       : NUMERO ET NIVEAU DU FICHIER RESULTAT B
C                  SI NFB = 0  NVEC = 1 EST OBLIGATOIRE
C  NTAB          : NOMBRE DE TABLEAUX ASSOCIES A LA S.D. B
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR   : P.L. GEORGE INRIA OCTOBRE 1980
C  PROGRAMMEUR   : TECHSONIC           TEL : 93 74 66 58
C                  POUR PRISE EN COMPTE DE ND=0
C .....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),U(*),V(*),NZB(16)
      COMMON/TRAVA1/NTITR(20),NDAT(2),NOMCR(6),LONREE,IMPR,IFIL(3)
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE (NEB,NZB(1))
C 100 FORMAT(1X,78('&')/' MODULE COSDB : ',20A4/1X,78('&')/)            #GB
C 200 FORMAT(1X,78('&')/' END OF MODULE COSDB '/1X,78('&')/)            #GB
C 300 FORMAT(' %% ERROR COSDB : NFB = 0 AND  NVEC > 1 . IMPOSSIBLE')    #GB
C 400 FORMAT(' ** WARNING COSDB : WRITE YOURSELF THE ',I6,' B4 ARRAYS', #GB
C    +       ' ON THE FILE ',I6)                                        #GB
C 500 FORMAT(' %% ERROR COSDB : INPUT ND=0 ../..',/10X,                 #GB
C    +       'WHEN THE NUMBER OF DEGREE OF FREEDOM ISN''T CONSTANT',    #GB
C    +       /10X,'-NOE MUST BE AN INPUT PARAMETER OF COSDB')           #GB
C
  100 FORMAT(1X,78('&')/' MODULE COSDB : ',20A4/1X,78('&')/)            #F
  200 FORMAT(1X,78('&')/' FIN DU MODULE COSDB '/1X,78('&')/)            #F
  300 FORMAT(' %% ERREUR COSDB : NFB = 0 ET NVEC > 1 . IMPOSSIBLE')     #F
  400 FORMAT(' ** WARNING COSDB : FAIRE A LA MAIN LES ',I6,             #F
     +       ' ECRITURES SUR LE FICHIER ',I6)                           #F
  500 FORMAT(' %% ERREUR COSDB : ND=0 EN ENTREE ../..',/10X,            #F
     +       'DANS LE CAS OU LE NOMBRE DE DL EST NON CONSTANT',/10X,    #F
     +       'IL FAUT PASSER -NOE COMME PARAMETRE EN ENTREE DE COSDB')  #F
C
      IF ( IMPR .NE. 0 ) WRITE (IMPRIM,100) NTITR  

      LUVS = LUV
C
C  -----  TABLEAUX B0 ET B1   -----
C
      CALL INICSD(M,'B   ',NIB,NZB,16,NCBS,ICBS)
      NOMSD = ICHAR4('B   ')
      LB0   = MAX(LB0,32)
      CALL READRE(1,CHAR4(NB0),IAB0,LB0,M,I)
      CALL INTAB0(CHAR4(NOMSD),NIB,NTAB,M(IAB0))
C
C  -----  TABLEAUX B2 B3 B4  -----
C
      LB2  = 11
      LB3  =  2
      LB4  = LUVS
      CALL READRE(1,CHAR4(NB2),IAB2,LB2,M,I)
      CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,I)
      NTYB  = 2
      IF ( NVEC . LT. 0 ) NTYB = 5
      CALL READRE(NTYB,CHAR4(NB4),IAB4,LB4,M,I)
C
      LUVS      = LUVS / ( NTYB / 2 )
      
      IF ( ND.EQ.0) THEN
         WRITE(IMPRIM,500)
         STOP
      ELSE IF ( ND.LT.0 ) THEN
         NOE = -ND
         ND  = 0
      ELSE
         NOE = LUVS / ND
      END IF
      
      M(IAB2)   = NTYB
      M(IAB2+1) = 2
      NDSM = 1
      M(IAB2+2) = NDSM
      M(IAB2+3) = LUVS
      M(IAB2+4) = 1
      M(IAB2+5) = 1
      M(IAB2+6) = NOE
      M(IAB2+7) = IABS(NVEC)
      M(IAB2+8) = ND
      M(IAB2+9) = LUVS
      M(IAB2+10)=-1
C
      M(IAB3)   = 0
      M(IAB3+1) = LUVS
C
      NOPFI = 0
      CALL SDSAUV(M,'B   ',NFB,NIB,NZB,16,NCBS,ICBS,NOPFI)
      IF ( NFB .GT. 0 ) WRITE (NFB) LB4,(U(I),I=1,LB4)
      CALL TRTATA(U,M(IAB4),LB4)
      IF ( IABS(NVEC) .EQ. 1) GO TO 2
      IF ( NFB .GT. 0 ) THEN
         WRITE (NFB) LB4,(V(I),I=1,LB4)
      ELSE
         WRITE (IMPRIM,300)
         STOP
      END IF
      IF ( IABS(NVEC) .GT. 2 ) THEN
         WRITE (IMPRIM,400) IABS(NVEC)-2,NFB
      END IF
    2 CONTINUE
      IF ( IMPR .NE. 0 ) WRITE (IMPRIM,200)
      END
