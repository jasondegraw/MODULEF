      SUBROUTINE DRCR3R(MUDL,A,B0,NTDL,NDSM,NIVEAU,
     +                  B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  SP  DRCR3R
C                  ----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCENTES ET/OU REMONTEES D'UN SYSTEME DONT LA MATRICE EST
C  ----- FACTORISEE SOUS LA FORME A = L * U DITE DE GAUSS
C        L EST UNE MATRICE TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C        U EST UNE MATRICE TRIANGULAIRE SUPERIEURE
C        L ET U SONT RANGEES DANS A SOUS FORME PROFIL
C        A(I,J) NON NUL => A(J,I) NON NUL  (PROFIL SYMETRIQUE)
C        A NON SYMETRIQUE MUDL POINTE SUR LES COEFFICIENTS DIAGONAUX
C        LE SP CRMC3R A DU ETRE EXECUTE AUPARAVANT
C        VERSION REELLE SIMPLE PRECISION
C
C  PARAMETRES D'ENTREE:
C  --------------------
C  MUDL  : MUDL(1)=0,MUDL(I+1)= ADRESSE DU I-EME COEF DIAGONAL
C  A     : MATRICE FACTORISEE A=L*U
C  B0    : LES NDSM SECONDS MEMBRES  B0(NDSM,NTDC)
C  NTDL  : ORDRE DE LA MATRICE A
C  NDSM  : NBRE DE SECONDS MEMBRES
C  NIVEAU: 0  U*B=B0    REMONTEES SEULES EXACTES SEULEMENT SI B = B0
C          1  L*B=B0    DESCENTES SEULES
C          2  L*U*B=B0  DESCENTES,REMONTEES
C
C  PARAMETRES  DE  SORTIE:
C  -----------------------
C  B     :  TABLEAU DES RESULTATS  B (NDSM,NTDL)
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : A.PERRONNET LAN 189 ET IRIA PARIS OCTOBRE 77
C ......................................................................
C
      DOUBLE PRECISION SA,SAU,S
      DIMENSION MUDL(*),A(*),B0(*),B(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
    2 FORMAT(1X,130('%')/' ERREUR:DANS DRCR3R (A NON SYMETRIQUE) NIVEAU=
     +',I12,' VALEUR INTERDITE'/1X,130('%'))
C
C     COHERENCE DU PARAMETRE NIVEAU
C     -----------------------------
C
      IF(NIVEAU.GE.0  .AND.  NIVEAU.LE.2) GOTO 1
      WRITE (IMPRIM,2) NIVEAU
      STOP
C
C     LES DESCENTES
C     -------------
C
    1 IF(NIVEAU.EQ.0)GOTO 10
      IA=0
      MUDLI=0
         DO 500 I=1,NTDL
C         I1=I-1     OPTIM
         MUDLI1=MUDL(I+1)
         IH=(MUDLI1-MUDLI)/2
         IMI= I-IH
         IA0= IA
         IB0=(IMI-1) *NDSM
C
              DO 3 NC=1,NDSM
              SA=0.D0
              IA=IA0
              IB=IB0+NC
              IF(IH)4,4,5
C
    5              DO6  K=1,IH
                   SAU=A(IA+K)
                   SA=SA+SAU*B(IB)
                   IB=IB+NDSM
    6              CONTINUE
    4         B(IB)=B0(IB)-SA
    3         CONTINUE
         IA=IA+MUDLI1-MUDLI
         MUDLI=MUDLI1
  500    CONTINUE
      IF(NIVEAU.EQ.1)GOTO 100
C
C     LES REMONTEES
C     -------------
C
   10 NTDL1=NTDL+1
      IB=NTDL1
      MUDLI1=MUDL(NTDL1)
      IA=MUDLI1+1
         DO 11 II=1,NTDL
         I=NTDL1-II
         MUDLI=MUDL(I)
         IH=(MUDLI1-MUDLI)/2
         IA=IA-1
         IB=IB-1
         IBN=IB*NDSM
         S=A(IA)
C
              DO 12 NC=1,NDSM
              B(IBN) = B(IBN)/S
              IBN= IBN-1
   12         CONTINUE
C
         IF(IH) 13,13,14
   14    IB0= IBN+NDSM
C
              DO 15 K=1,IH
              IA=IA-1
              IBB=IB0
              S=A(IA)
C
                   DO 16 NC=1,NDSM
                   B(IBN)=B(IBN)-B(IBB)*S
                   IBB=IBB-1
                   IBN=IBN-1
   16              CONTINUE
C
   15         CONTINUE
C
         IA=IA-IH
   13    MUDLI1=MUDLI
   11    CONTINUE
C
  100 RETURN
      END
