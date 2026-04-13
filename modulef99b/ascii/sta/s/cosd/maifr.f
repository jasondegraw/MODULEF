      SUBROUTINE MAIFR(M,NOEF,NOEFF,NOEU,NOFR,NBFR,NFMAIL,NIVMAI,
     +                 IMPRE,NZMAIL)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :   CALCULER : LE NOMBRE DE NOEUDS FRONTALIERS : NOEF
C  ---     LE NOMBRE DE NOEUDS QUI APPARTIENNENT A CERTAINS
C           NUMEROS DE REFERENCE FOURNIS PAR L UTILISATEUR : NOEFF
C          LE TABLEAU NOEU QUI PERMET DE FAIRE UNE SYNTHESE DES
C           DIFFERENTS TYPES DE NOEUDS:INTERNES,FRONTALIERS...
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  --------------
C  NBFR          : NOMBRE DE NUMEROS DECREFERENCE A CONSIDERER
C  NOFR          : LISTE DES NUMEROS DE REFERENCE QUI INTERESSENT
C  NFMAIL,NIVMAI : NUMERO DE SUPPORT ET DE NIVEAU DE LA SD MAIL
C  NOEF          : NOMBRE DE NOEUDS FRONTALIERS ( SORTIE )
C  NOEFF         : NOMBRE DE NOEUDS APPARTENANT A L UN DES NUMEROS
C                   DE REFERENCES FOURNIT DANS NOFR ( S )
C  NOEU          : TABLEAU DE DIMENSION NOMBRE DE NOEUDS DU MAILLAGE
C                   NOEU(I)=0 SI LE NOEUD I EST INTERNE
C                   NOEU(I)=-1 SI LE NOEUD I EST FRONTALIER MAIS
C                    SON NUMERO DE REFERENCE N EST PAS DANS NOFR
C                   NOEU(I)=NUMERO DE REFERENCE DU NOEUD I
C                    QUAND CE NUMERO FIGURE DANS NOFR  ( S )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU  INRIA VERSION 1    1978
C  ...................................................................
      DIMENSION  M(*),MM(26),NOFR(*),NOEU(*),NZMAIL(3,0:21)
10000 FORMAT(' NE , NOE , NCOPNP , NCACAR , NOPFI , NDSD : ',6I5)
 1111 FORMAT(' ** ELEMENT NUMERO ',I3,'  ADRESSE INITIALE ',I5)
10001 FORMAT(' NFRON , NTYE , NTALIR , NNO , NCEL : ',5I5)
  106 FORMAT(' %% ERREUR MAIFR : TABLEAU ',A4,' NON TROUVE ')
 1000 FORMAT(' NN1 , NTRIA , NTQUA : ',3I6)
10002 FORMAT(' NNN1 , NBARE , NBSOME , MM : ',4I5/26I4)
  105 FORMAT(' %% ERREUR MAIFR : NO DE REFERENCE DES FACES EN BIDIM')
10003 FORMAT(' NOEF , NOEFF : ',2I5)
C
      IAMAI2 = NZMAIL(2,2)
      IAMAI3 = NZMAIL(2,3)
      IAMAIB = NZMAIL(2,12)
      IAMAID = NZMAIL(2,13)
      IAMAIG = NZMAIL(2,16)
      IAMAII = NZMAIL(2,18)
      IAMAIJ = NZMAIL(2,19)
      IAMAIK = NZMAIL(2,20)
      IAMAIL = NZMAIL(2,21)
      IMPRIM = IINFO('I')
      NEG    = M(IAMAI3)
      NOEG   = M(IAMAI3+1)
      NCOPNP = M(IAMAI2+7)
      NCACAR = M(IAMAI2+6)
      NOPFI  = M(IAMAI2+11)
      NDSD   = M(IAMAI3+3)
      IF(NDSD.EQ.0) NDSD=1
      IF(IMPRE.LT.-5) WRITE (IMPRIM,10000) NEG,NOEG,NCOPNP,NCACAR,
     +         NOPFI,NDSD
C
C     INITIALISATIONS
C     ---------------
      DO 2 I=1,NOEG
           NOEU(I)=0
    2 CONTINUE
C
C     NOMBRE DE POINTS D'UNE ARETE
C     ---------------------------
      NNN1   = 0
      NTRIA  = 0
      NTQUA  = 0
      NDIM   = M(IAMAI2)
      NTYELM = M(IAMAI2+2)
      IF(NDIM .NE. 2) CALL READRE(1,':TAB',IATABA,21,M,NRET)
      CALL NBNINT(NTYELM,NDIM,M(IAMAIB),M(IAMAID),M(IAMAIG),M(IAMAIJ),
     +            M(IAMAIK),NNN1,NTRIA,NTQUA,M(IATABA),NSAMSO)
      IF(IMPRE.LE.-4)WRITE (IMPRIM,1000) NNN1,NTRIA,NTQUA
      NOEF  = 0
      NOEFF = 0
C
      IDEP  = 8
      IF(NCACAR.EQ.0) IDEP=7
      IA=IAMAIL-1
C     -----------------------
C     BOUCLE SUR LES ELEMENTS
C     ------------------------
      DO 100  I=1,NEG
         IF(IMPRE.LT.-5) WRITE (IMPRIM,1111) I,IA
C AS1     TOUS LES TABLEAUX SONT EN MEMOIRE CENTRALE (NOPFI=0)
         IF(NOPFI.EQ.0) GO TO 300
C AS2     CHAQUE TABLEAU CONSTITUE UN ENREGISTREMENT
         IA     = IAMAIL-1
         READ(NFMAIL) LE,(M(IAMAIL+I1-1),I1=1,LE)
  300    CONTINUE
         NFRON  = M(IA+3)
         NTYE   = M(IA+2)
         NTALIR = M(IA+5)
         IF(NFRON.EQ.0) GO TO 99
C             ---   L'ELEMENT EST FRONTALIER   ---
C             NOMBRE DE NOEUDS DE L'ELEMENT
          NNO    = M(IA+IDEP-1)
C             GEOMETRIE DE L'ELEMENT
          NCEL   = M(IAMAIB+NTYE-1)
        IF(IMPRE.LT.-5) WRITE (IMPRIM,10001) NFRON,NTYE,NTALIR,NNO,NCEL
          DO 111 IJ=1,26
             MM(IJ)=0
  111     CONTINUE
          NADR   = IA
C         TROUVER  L'ADRESSE QUI PRECEDE LE DEBUT DU DERNIER TABLEAU
C         CE TABLEAU CONTIENT LE NUMERO DES FRONTIERES
          IA     = IA+IDEP-1+NNO
          NTALIR = NTALIR-1
          CALL AELESU(M,NCOPNP,NTYE,NTALIR,IAMAII,IAMAIJ,IA,0)
C         VOIR SI L'ELEMENT APPARTIENT A L'UNE DES FRONTIERES NOFR
          INDIC  = NADR +IDEP-1
          INING  = M(IA+1)
          NBFAC  = NBFACE(NCEL)
          NBSOM  = NBSOME(NCEL)
          NBARE  = NBARET(NCEL)
          LL1    = NBSOM+NBARE
          LL     = LL1+NBFAC
          IF (INING .EQ. 1) THEN
C
C             NUMEROS DES FACES DES ARETES ET SOMMETS
C             ---------------------------------------
              CALL TRTATA(M(IA+2),MM,LL)
          ELSE IF (INING .EQ. 2) THEN
C
C             ---   NOS DES ARETES ET DES SOMMETS
C             -----------------------------------
              CALL TRTATA(M(IA+2),MM(NBFAC+1),LL1)
          ELSE IF (INING .EQ. 3) THEN
C
C             ---   NOS DES SOMMETS SEULEMENT
C             ------------------------------
              CALL TRTATA(M(IA+2),MM(NBARE+NBFAC+1),NBSOM)
          END IF
C
          IF (IMPRE.LT.-5) WRITE (IMPRIM,10002) NNN1,NBARE,NBSOM,
     +       (MM(IJ),IJ=1,26)
          NUMER  = 0
          DO 6 K=1,LL
              DO 7  J=1,NBFR
                 IF(MM(K) .NE. NOFR(J)) GO TO 7
                 NUMER  = 1
                 GO TO 6
    7         CONTINUE
              MM(K)  = -1
C             L'ELEMENT N'EST PAS SUR LA 3EME FRONTIERE
    6     CONTINUE
          IF(NUMER.EQ.1) GO TO 8
C             CET ELEMENT N'EST PAS A PRENDRE EN COMPTE
              IA    = IA+NFRON
              GO TO 100
    8         CONTINUE
              IN     = INDIC
              IF(NSAMSO.EQ.1)GO TO 17
C             ---   LES SOMMETS   ---
              DO 9 J=1,NBSOM
                   NOEU(M(INDIC+J)) = MM(NBARE+NBFAC+J)
    9         CONTINUE
              IN     = INDIC+NBSOM
   17         IF(NNN1.EQ.0)GO TO 18
C             ---   LES POINTS SUR LES ARETES   ---
              DO 10 J=1,NBARE
                 DO 11 KK=1,NNN1
                    NOEU(M(IN+KK))=MM(NBFAC+J)
   11            CONTINUE
                 IN  = IN+NNN1
   10         CONTINUE
   18         IF((NDIM.EQ.2).OR.(NTRIA.EQ.0.AND.NTQUA.EQ.0))GO TO 16
              DO 12 J=1,NBFAC
                 NPFAC  = M(IATABA+3*(J-1)+NCEL-5)
                 IF(NPFAC.EQ.0) GO TO 12
                 DO 13 KK=1,NPFAC
                    NOEU(M(IN+KK)) = MM(J)
   13            CONTINUE
                 IN = IN+NPFAC
   12         CONTINUE
   16         IA = IA+NFRON
              GO TO 100
C             L ELEMENT N'ETAIT PAS FRONTALIER  MISE A JOUR
C             DE L'ADRESSE DANS LE CAS OU TOUT LE TABLEAU MAIL
C             EST EN MEMOIRE CENTRALE
   99         IF(NOPFI.NE.0) GO TO 100
              IA = IA+IDEP-1+M(IA+IDEP-1)
        CALL AELESU(M,NCOPNP,NTYE,NTALIR,IAMAII,IAMAIJ,IA,NFRON)
  100 CONTINUE
C
C     CALCUL  DU NOMBRE DE POINTS DU MAILLAGE FRONTALIER
C     --------------------------------------------------
      DO  30 I=1,NOEG
          IF(NOEU(I)) 31,30,32
   32        NOEFF = NOEFF+1
   31        NOEF  = NOEF+1
   30 CONTINUE
      IF(IMPRE.LT.-5) WRITE (IMPRIM,10003) NOEF,NOEFF
      IF ( NDIM .NE. 2 ) CALL TUER(':TAB',M)
      END
