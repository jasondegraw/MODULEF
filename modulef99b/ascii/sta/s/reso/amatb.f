       SUBROUTINE AMATB(M,NFAMAT,NIAMAT,NFBE,NIBE,NFBS,NIBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PRODUIT D UNE S.D.E. AMAT PAR UNE S.D.E. B
C  ---   C A D D UNE MATRICE OU SEULS LES NON ZERO SONT STOCKES PAR NDSM
C       VECTEURS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  --------------------
C  M      : SUPER-TABLEAU DE TRAVAIL
C  NF(NI)SD : FICHIER ET NIVEAU DES SDE AMAT B ET DE LA SDS B
C  NF >= 0
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA PARIS DECEMBRE  1979
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),KAMAT(22),KB(16)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALAMAT/NEAMAT,NAMAT0,IAMAT0,LAMAT0,NAMAT1,IAMAT1,LAMAT1,
     +                     NAMAT2,IAMAT2,LAMAT2,NAMAT3,IAMAT3,LAMAT3,
     +                     NAMAT4,IAMAT4,LAMAT4,NAMAT5,IAMAT5,LAMAT5,
     +                     NAMAT6,IAMAT6,LAMAT6
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      EQUIVALENCE (KAMAT(1),NEAMAT),(KB(1),NEB)
  100 FORMAT(1X,78('&')/' MODULE AMATB : ',20A4/1X,78('&')/)
  200 FORMAT(1X,78('&')/' FIN DU MODULE AMATB '/1X,78('&')/)
  101 FORMAT(' S.D.E. AMAT   ( NFAMAT ET NIAMAT ) : ',2I6/
     +       ' S.D.E. B      ( NFBE   ET NIBE   ) : ',2I6/
     +       ' S.D.S. B      ( NFBS   ET NIBS   ) : ',2I6)
    7 FORMAT(' %% ERREUR AMATB : NFAMAT=',I5,' NFBE=',I5,' NFBS='
     +,I5,' CES VALEURS DOIVENT ETRE >=0'/)
    3 FORMAT(' %% ERREUR AMATB : LES CARACTERISTIQUES SUIVANTES
     + DE LA MATRICE A ET DES VECTEURS B DOIVENT ETRE IDENTIQUES.'/
     +' TYPE (NTY) =',2I5/
     +' NBRE CONSTANT DE D.L PAR NOEUDS (ND)=',2I5/
     +' NBRE DE NOEUDS (NOE) =',2I7/
     +' ORDRE DE LA MATRICE ET  DES VECTEURS (NTDL)=',2I8/)
 1001 FORMAT(' %% ERREUR AMATB : CODE STOCKAGE B NCODSB=',I5,
     +' AU LIEU DE-1'/)
C
C     IMPRESSION DU TITRE
C     -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,101) NFAMAT,NIAMAT,NFBE,NIBE,
     +                    NFBS,NIBS
      IF(NFAMAT .GE.0 .AND. NFBE .GE. 0 .AND. NFBS .GE. 0) GOTO 6
      WRITE (IMPRIM,7) NFAMAT,NFBE,NFBS
      STOP
C
C     RESTAURATION DE LA S.D.E. AMAT
C     -----------------------------
    6 CALL SDREST(M,'AMAT',NFAMAT,NIAMAT,KAMAT,22,              NCAMAT,
     +ICAMAT)
      IF(NFAMAT.GT.0) READ(NFAMAT) LE,(M(IAMAT6-1+I),I=1,LE)
      NTDL   = M(IAMAT2   )
      NTY    = M(IAMAT2+ 1)
      NCODSA = M(IAMAT2+ 5)
      ND     = M(IAMAT2+ 6)
      NOE    = M(IAMAT2+ 7)
C
C     RESTAURATION DE LA S.D.E. B
C     ---------------------------
      CALL SDREST(M,'B   ',NFBE,NIBE,KB,16,NCBE,ICBE)
      IF(NFBE .GT. 0) READ(NFBE) LE,(M(IAB4-1+I),I=1,LE)
      NTY1   = M(IAB2)
      NDSM   = M(IAB2+2)
      NOE1   = M(IAB2+6)
      ND1    = M(IAB2+8)
      LE     = M(IAB2+9)
      I      = M(IAB2+10)
      NERROR = 0
      IF(I .EQ. -1) GOTO 11
      WRITE (IMPRIM,1001) I
      NERROR = 1
C
C     ETUDE DE COMPATIBILITE
C     ----------------------
   11 IF(NTY.EQ.NTY1
     +.AND. ND.EQ.ND1 .AND. NOE.EQ.NOE1 .AND. NTDL.EQ.LE)  GOTO 2
      WRITE (IMPRIM,3) NTY,NTY1,ND,ND1,NOE,NOE1,NTDL,LE
      NERROR=1
    2 IF(NERROR.NE.0) STOP
      CALL TYPMOT(NTY,NBREMO)
C
C     SI LA S.D.E. B EST AUSSI LA S.D.S. B CREATION D UN TABLEAU BS
C     -------------------------------------------------------------
      NBE    = NB4
      IABE   = IAB4
      LE     = NBREMO * NDSM * NTDL
      IF(NIBE .NE. NIBS) GOTO 12
      NB4    = ICHAR4(':BS ')
      IAB4   = 0
      LB4    = 0
      NCBS   = NCBE
      ICBS   = ICBE
      GOTO 13
C
C     LA S.D.E. B ET LA S.D.S. B SONT DIFFERENTES
C     -------------------------------------------
   12 CALL COPISD(M,'B   ',4,NIBE,NCBE,ICBE,NIBS,NCBS,ICBS)
      CALL INICSD(M,'B   ',NIBS,KB,16,NCBS,ICBS)
   13 LB4   = MAX0(LE,LB4)
      CALL READRE(NTY,CHAR4(NB4),IAB4,LB4,M,I)
C
C     CALCUL DU PRODUIT BS <= A * BE
C     ------------------------------
      IF (NTY .GE. 5) GOTO 14
      CALL AMA2BR(NCODSA,NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),
     +            NDSM,M(IABE),M(IAB4))
      GOTO 15
   14 CALL AMA2BD(NCODSA,NTDL,M(IAMAT4),M(IAMAT5),M(IAMAT6),
     +            NDSM,M(IABE),M(IAB4))
   15 IF (NIBE .NE. NIBS) GOTO 16
C
C     MISE A JOUR DU DERNIER TABLEAU DE LA S.D.S. B
C     ---------------------------------------------
      CALL RENOMM(CHAR4(NB4),CHAR4(NBE),IAB4,LB4,M)
C
C     SAUVEGARDE DE LA S.D.S. B
C     -------------------------
   16 CALL SDSAUV(M,'B   ',NFBS,NIBS,KB,16,NCBS,ICBS,NMBS)
      IF(NFBS .GT. 0) WRITE(NFBS) LE,(M(IAB4-1+I),I=1,LE)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200)
      END
