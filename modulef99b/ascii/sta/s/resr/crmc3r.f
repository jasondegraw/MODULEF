      SUBROUTINE CRMC3R(MUDL,A0,NTDL,EPS,NENTRE,IMPRE,A,NRETOU)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
C  BUT: FACTORISATION  A=L.U POUR UNE MATRICE INVERSIBLE NON SYMETRIQUE
C  ---- MAIS  A PROFIL SYMETRIQUE
C
C  PARAMETRES D'ENTREE:
C  --------------------
C  MUDL  :MUDL(1)=0
C         MUDL(I+1)=ADRESSE DU I-EME COEFFICIENT DIAGONAL
C  A0    :MATRICE AVANT FACTORISATION
C  NTDL  :ORDRE DE LA MATRICE A0 ET A
C  EPS   :PRECISION DE LA FACTORISATION
C  NENTRE:=0 RETOUR AU PROGRAMME DES DETECTION D'UN PIVOT < EPS
C         =1 LES CALCULS SE POURSUIVENT  DANS TOUS LES CAS
C
C  PARAMETRES DE SORTIE:
C  ---------------------
C  A     :MATRICE L ET  U  APRES FACTORISATION
C  NRETOU:=0 SI AUCUN PIVOT  N'EST < EPS EN RELATIF
C         =1 SINON
C
C  REMARQUES:
C  ----------
C  PIVOT =(A0(IDIAGONAL)-SA)/A0(IDIAGONAL)
C  A0 ET  A PEUVENT  ETRE CONFONDUES A L APPEL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: A.PERRONNET   LAN189 ET IRIA  PARIS  OCTOBRE 1977
C ......................................................................
      DOUBLE PRECISION  S,S1,SAU,SA
      DIMENSION MUDL(*),A0(*),A(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   15    FORMAT(131('%')/' RESULTATS A VERIFIER: LE',I7,' COEFFICIENT
     +   DIAGONAL EST EN RELATIF AU DESSOUS DE LA PRECISION '/
     +   'EPS=',G15.7,' X=',G15.7,' A0= ',G15.7/131('%'))
C
      NRETOU=0
      MUDLI=0
         DO 1 I=1,NTDL
C         I1=I-1    OPTIM
C
C        TRAITEMENT DE LA I-EME LIGNE DE L ET COLONNE DE U     (A=L*U)
C
         MUDLI1=MUDL(I+1)
         IH=(MUDLI1-MUDLI)/2
C        IH=NOMBRE DE COEFFICIENTS DE LA I-EME LIGNE (DIAGONALE EXCLUE)
         SA=0.D0
         IF(IH) 2,2,3
    3    IMI=I-IH
C        IMI=N0 DE LA 1-ERE COLONNE  NON NULLE DE LA I-EME LIGNE
         IA0=MUDLI
         IA1=MUDLI+IH
         MUDLJ=MUDL(IMI)
         IMI1=IMI-1
C             BOUCLE SUR LES COLONNES  DE LA I-EME  LIGNE DE L
C             BOUCLE SUR LES LIGNES    DE LA I-EME  COLONNE DE U
              DO 4 JJ=1,IH
              J =IMI1+JJ
C              J1=J-1     OPTIM
              MUDLJ1=MUDL(J+1)
              JH=(MUDLJ1-MUDLJ)/2
              JMI=J-JH
              JA0=MUDLJ
              JA1=MUDLJ+JH
C             JA0 POINTE EN TETE DE LA J-EME LIGNE
C             JA1 POINTE EN TETE DE LA J-EME COLONNE
              IS=IMI-JMI
              IF (IS)5,5,6
C
    5         MA=JMI
              IA=IA0-IS
              JA=JA0
              IAA=IA1-IS
              JAA=JA1
              GOTO 7
C
    6         MA=IMI
              IA=IA0
              JA=JA0+IS
              IAA=IA1
              JAA=JA1+IS
C
    7         S=0.D0
              S1=0.D0
C
              K1=J-MA
              IF(K1) 9,9,8
C
    8              DO 10 K=1,K1
C                  L(I,J)
                   SAU=A(IA+K)
                   S=S+SAU*A(JAA+K)
C                  U(J,I)
                   SAU=A(JA+K)
                   S1=S1+SAU*A(IAA+K)
   10              CONTINUE
C
    9         IA=IA+K1+1
              IAA=IAA+K1+1
              A(IA)=(A0(IA)-S)/A(MUDLJ1)
              A(IAA)=A0(IAA)-S1
              MUDLJ=MUDLJ1
    4         CONTINUE
C
C        TRAITEMENT DU I-EME COEFFICIENT DIAGONAL
C
              DO 11 K=1,IH
              SAU=A(IA0+K)
              SA=SA+SAU* A(IA1+K)
   11         CONTINUE
C
    2    AA=A0(MUDLI1)
         X=AA-SA
C        TEST SUR LA PRECISION DU PIVOT
         IF(ABS(X)-EPS*ABS(AA)) 13,13,14
C        AU DESSOUS DE LA PRECISION
   13    WRITE (IMPRIM,15) I,EPS,X,AA
         NRETOU=1
         IF(NENTRE) 14,16,14
C
   14    A(MUDLI1)=X
         MUDLI=MUDLI1
    1    CONTINUE
C
   16 NL=NTDL
      IF(IABS(IMPRE)-6) 17,18,19
   18 NL=10
   19 CALL ECRIA1(1,NL,2,MUDL,A)
C
   17 RETURN
      END
