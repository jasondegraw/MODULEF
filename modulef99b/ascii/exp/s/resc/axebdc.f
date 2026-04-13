      SUBROUTINE AXEBDC(NTDL,NDSM,A,B,X)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. AXEBDC
C                   --------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++L
C BUT : CALCUL DE X TEL QUE A * X = B
C ----- A MATRICE DIAGONALE , B(NDSM,NTDL) LES SECONDS MEMBRES
C       X(NDSM,NTDL) LA SOLUTION
C       TOUTES LES VARIABLES COMPLEXES SIMPLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL  : ORDRE DE LA MATRICE A
C NDSM  : NBRE DES SECONDS MEMBRES
C A     : MATRICE DIAGONALE A(NTDL)
C B     : SECONDS MEMBRES
C
C PARAMETRE-RESULTAT:
C -------------------
C X     : SOLUTIONS DE A * X = B
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC   93 74 94 71
C D'APRES     : AXEBDD 
C ......................................................................
      COMPLEX A,B,X
      PARAMETER (EPS = 1.E-06)
      DIMENSION A(*),B(NDSM,*),X(NDSM,*)
C   3 FORMAT(' ERROR AXEBDC : THE',I12,'-EME  DIAGONAL COEFF OF ',      #GB
C    +       'A IS NULL .A*X=B NON INVERSIBLE'/1X,130('%'))             #GB
    3 FORMAT(' ERREUR AXEBDC : LE',I12,'-EME COEFF DIAGONAL DE ',       #F
     +       'A EST NUL.A*X=B NON INVERSIBLE'/1X,130('%'))              #F
C
      IMPRIM=IINFO('I')
      DO 1 I=1,NTDL
         IF ( CABS(A(I)) .LE.  EPS) THEN
            WRITE (IMPRIM,3) I
            CALL ARRET(3) 
         ELSE
            DO 2 N=1,NDSM
                X(N,I)=B(N,I)/A(I)
    2       CONTINUE
         END IF
    1 CONTINUE
      END
