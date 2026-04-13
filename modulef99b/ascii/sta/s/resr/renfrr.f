      SUBROUTINE RENFRR(X,X1,ADRES,NDL,NOE,NSECM)
C ------------------------------------------------
C
C                S.P. RENFRR
C -------------------------------------------------
C
C  BUT : RENUMEROTATION DE LA SOLUTION
C        RESOLUTION PAR LA METHODE FRONTALE
C
C  PARAMETRE D ENTREE
C --------------------
C  X : TABLEAU CONTENANT LA SOLUTION NON RENUMEROTEE
C  ADRES : ADRESSE DANS X DU PREMIER DEGRE DE LIBERTE D UN NOEUD
C  NDL   : NOMBRE DE DEGRE DE LIBERTE DU NOEUD I
C  NOE   : NOMBRE DE NOEUDS
C  NSECM : NOMBRE DE SECONDS MEMBRES
C *****************************************************************
C   D STEER
C *****************************************************************
C
      INTEGER ADRES
      DIMENSION ADRES(*),NDL(*)
      DIMENSION X(NSECM,*),X1(NSECM,*)
C
C
      K1=0
      DO 30 NS=1,NSECM
      DO 30 I=1,NOE
      K=ADRES(I)
      NDG=NDL(I)
      DO 30 J=1,NDG
      X1(NS,K1+1)=X(NS,K+J)
      K1=K1+1
   30 CONTINUE
      END
