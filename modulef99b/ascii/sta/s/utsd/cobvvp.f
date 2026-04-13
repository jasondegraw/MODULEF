       SUBROUTINE COBVVP(M,XM,DM,NFVVPR,NIVVPR,IVEC,NFBS,NIBS,ND,INDF)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : EXTRAIRE LE VECTEUR PROPRE IVEC DE LA S.D VVPR ET LE METTRE
C  ---   DANS UNE S.D B ( A UNE PAGE )
C        OU EXTRAIRE TOUT LES VECTEURS PROPRES DE LA S.D VVPR ET LES
C        METTRE DANS UNE S.D B ( D'AUTANT DE PAGES )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C  M     : SUPER-TABLEAU DE TRAVAIL
C  NF(NI)SD : VVPR ( VECTEURS PROPRES EN ENTREE )
C             B    (   '         '    EN SORTIE )
C  IVEC  : 0     ==> TOUT LES VECTEURS
C          SINON ==> LE VECTEUR NUMERO IVEC
C  ND    : NBRE DE DL / NOEUD S'IL EST CONSTANT, -NOE SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : PL GEORGE INRIA 1985
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C                POUR PRISE EN COMPTE DE ND=0 
C  ...................................................................
      PARAMETER (PI = 3.14159)
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),KB(16),KVVPR(16)
      DOUBLE PRECISION DM(*)
      LOGICAL INDF
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALVVPR/NEVVPR,NVVP0,IAVVP0,LVVP0,NVVP1,IAVVP1,LVVP1,
     +                     NVVP2,IAVVP2,LVVP2,NVVP3,IAVVP3,LVVP3,
     +                     NVVP4,IAVVP4,LVVP4
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE (KB(1),NEB),(KVVPR(1),NEVVPR)
   90 FORMAT(' ** WARNING COBVPP : ON NE CALCUL PAS LES INTERVALLES DE' #F
     +       ,' FREQUENCE')                                             #F
  100 FORMAT(1X,78('&')/' MODULE COBVVP : ',20A4/1X,78('&'),/)          #F
  200 FORMAT(1X,78('&')/' FIN DU MODULE COBVVP '/1X,78('&'),/)          #F
  110 FORMAT(' S.D.E. VVPR                 (NFVVPR ET NIVVPR) : ',2I6/  #F
     +       ' S.D.S. B                    (NFBS   ET NIBS  ) : ',2I6)  #F
  120 FORMAT(' NUMERO DU VECTEUR PROPRE SAUVE          (IVEC) : ',I6)   #F
  130 FORMAT(' TOUT LES VECTEURS PROPRES SONT SAUVES (NBBLOC) : ',I6)   #F
  140 FORMAT(' %% ERREUR COBVVP : LA S.D VVPR NE CONTIENT PAS',         #F
     +       ' DE VECTEURS PROPRES')                                    #F
  150 FORMAT(' %% ERREUR COBVVP : ON VEUT SAUVER LE VECTEUR ',I6/       #F
     +       '    IL N''Y A QUE ',I6,' VECTEURS DANS LA S.D.E. ')       #F
  160 FORMAT(' ** WARNING COBVVP : LES ',I6,' SAUVEGARDES SONT FAITES ')#F
  170 FORMAT(' %% ERREUR COBVVP : ND=0 EN ENTREE ../..',/10X,           #F
     +       'DANS LE CAS OU LE NOMBRE DE DL EST NON CONSTANT',/10X,    #F
     +       'IL FAUT PASSER -NOE COMME PARAMETRE EN ENTREE DE COBVVP') #F
C
C  90 FORMAT(' ** WARNING COBVPP : ON NE CALCUL PAS LES INTERVALLES DE' #GB
C    +       ,' FREQUENCE')                                             #GB
C 100 FORMAT(1X,78('&')/' MODULE COBVVP : ',20A4/1X,78('&'),/)          #GB
C 200 FORMAT(1X,78('&')/' FIN DU MODULE COBVVP '/1X,78('&'),/)          #GB
C 110 FORMAT(' S.D.E. VVPR                 (NFVVPR ET NIVVPR) : ',2I6/  #GB
C    +       ' S.D.S. B                    (NFBS   ET NIBS  ) : ',2I6)  #GB
C 120 FORMAT(' NUMERO DU VECTEUR PROPRE SAUVE          (IVEC) : ',I6)   #GB
C 130 FORMAT(' TOUT LES VECTEURS PROPRES SONT SAUVES (NBBLOC) : ',I6)   #GB
C 140 FORMAT(' %% ERREUR COBVVP : LA S.D VVPR NE CONTIENT PAS',         #GB
C    +       ' DE VECTEURS PROPRES')                                    #GB
C 150 FORMAT(' %% ERREUR COBVVP : ON VEUT SAUVER LE VECTEUR ',I6/       #GB
C    +       '    IL N''Y A QUE ',I6,' VECTEURS DANS LA S.D.E. ')       #GB
C 160 FORMAT(' ** WARNING COBVVP : LES ',I6,' SAUVEGARDES SONT FAITES ')#GB
C 170 FORMAT(' %% ERREUR COBVVP : ND=0 EN ENTREE ../..',/10X,           #GB
C    +       'DANS LE CAS OU LE NOMBRE DE DL EST NON CONSTANT',/10X,    #GB
C    +       'IL FAUT PASSER -NOE COMME PARAMETRE EN ENTREE DE COBVVP') #GB


C
C     IMPRESSION DU TITRE
C     -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE

      IF (ND.EQ.0) THEN
         WRITE(IMPRIM,170)
         STOP
      END IF

      IF ( IMPRE .GE. 2 ) THEN
         WRITE (IMPRIM,110) NFVVPR,NIVVPR,NFBS,NIBS
         IF ( IVEC .NE. 0 ) THEN
            WRITE (IMPRIM,120) IVEC
         END IF
      END IF
C
C     S.D.E VVPR . RESTAURATION EN M.C
C     --------------------------------
      CALL SDREST(M,'VVPR',NFVVPR,NIVVPR,KVVPR,16,
     +            NCVVPR,ICVVPR)
      IF ( NFVVPR .GT. 0) CALL LSVVPR(M,NFVVPR,ICVVPR)
C
      NTVALP = M( IAVVP2     )
      NVALPR = M( IAVVP2 + 1 )
      NTVECP = M( IAVVP2 + 2 )
      NCVEPR = M( IAVVP2 + 3 )
      NEBER  = M( IAVVP2 + 4 )
      NEXVEC = M( IAVVP2 + 6 )
C
      NBTAB = 0
      IF (INDF) THEN
      NBTAB = 1
C
C       CALCUL DE LA FREQUENCE ASSOCIE A CHAQUE VALEUR
C       PROPRE ET STOCKAGE DANS LE TABLEAU VALP ASSOCIE
C       A LA S.D B
        IF (NEBER .EQ. 0) THEN
          CALL TYPMOT(NTVALP,NBREMO)
          LONG1 = NBREMO * NVALPR
          CALL READRE(NTVECP,'VALP',IAVALP,LONG1,M,NRET)
          CALL INICSD(M,'B   ',NIBS,KB,16,NCBS,ICBS)
          LB0 = 32
          CALL READRE(1,CHAR4(NB0),IAB0,32,M,NRET)
          LB1 = 22
          CALL READRE(1,CHAR4(NB1),IAB1,LB1,M,NRET)
          M(IAB0 + 31) = 1
          M(IAB1 )   = ICHAR4('VALP')
          M(IAB1 + 1) = IAVALP
          M(IAB1 + 2) = LONG1
          M(IAB1 + 3) = NTVECP
          IF (NTVECP .EQ. 2) THEN
            DO 10 I = 0 , NVALPR -1
   10          XM(IAVALP+I) = SQRT(ABS(XM(IAVVP3 + I)))/(2*PI)
          ELSE
             IADRF = (IAVALP-1)/NBREMO + 1
             IADR3 = (IAVVP3-1)/NBREMO + 1
             DO 20 I = 0 , NVALPR -1
   20          DM(IADRF+I) = SQRT(ABS(DM(IADR3 + I)))/(2*PI)
          ENDIF
         CALL SDSAUV(M,'B   ',0,NIBS,KB,16,NCBS,ICBS,NOPFI)
        ELSE
          WRITE(IMPRIM,90)
        ENDIF
      ENDIF
      IF ( NEXVEC .EQ. 0 ) THEN
         WRITE (IMPRIM,140)
         STOP
      END IF
      IF ( IVEC .EQ. 0 ) THEN
         IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,130) NVALPR
      ELSE
         IF ( IVEC .GT. NVALPR ) THEN
            WRITE (IMPRIM,150) IVEC,NVALPR
            STOP
         END IF
      END IF
C
C     UN SEUL VECTEUR A SAUVER
C     ------------------------
      IMPRS = IMPRE
      IMPRE = 0
      IAAUX = 0
      NBREM = NCVEPR
      IF ( NTVECP .EQ. 5 ) NBREM = 2 * NBREM
      LONG = NBREM
      IF ( IVEC .EQ. 0 ) LONG = 2 * LONG
      CALL READRE(NTVECP,'AUXV',IAAUX,LONG,M,NRET)
      K = IAVVP4 + NBREM * ( IVEC - 1 )
      IF ( IVEC .NE. 0 ) THEN
         CALL TRTATA(M(K),M(IAAUX),NBREM)
         NVEC = 1
         IF ( NTVECP .EQ. 5 ) NVEC = -1
         CALL COSDB(M,NVEC,M(IAAUX),M(IAAUX),NBREM,ND,NFBS,NIBS,NBTAB)
      ELSE
C
C     SAUVER TOUT LES VECTEURS
C     ------------------------
         NVEC = NVALPR
         IF ( NTVECP .EQ. 5 ) NVEC = - NVALPR
         DO 5 IVEC=1,NVALPR
            IAAU1 = IAAUX
            IF ( IVEC .EQ. 2 ) IAAU1 = IAAUX + NBREM
            K = IAVVP4 + NBREM * ( IVEC - 1 )
            CALL TRTATA(M(K),M(IAAU1),NBREM)
            IF ( IVEC .EQ. 1  .AND. NVALPR .NE. 1 ) GO TO 5
            IF ( IVEC .EQ. 2  .OR.  NVALPR .EQ. 1 )  THEN
               CALL COSDB(M,NVEC,M(IAAUX),M(IAAU1),NBREM,ND,NFBS,NIBS,
     + NBTAB)
            ELSE
               WRITE (NFBS) NBREM,(M(IAAU1+J-1),J=1,NBREM)
            END IF
    5    CONTINUE
         WRITE (IMPRIM,160) NVALPR
      END IF
      CALL TUER('AUXV',M)
      IMPRE = IMPRS
C
       CALL IMB(M,NFBS,NIBS,IMPRE)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
      END
