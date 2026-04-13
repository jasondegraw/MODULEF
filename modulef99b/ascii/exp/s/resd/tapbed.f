      SUBROUTINE TAPBED(NCODST,MU,A,X,NDSM,NTDL,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          UTILITAIRE APBEBR
C                          -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:
C ----  T
C     Y= A*X  Y,X TABLEAUX (NDSM,NTDL)  A MATRICE PROFIL SYMETRIQUE
C                                          OU DIAGONALE
C                                          OU NON SYMETRIQUE
C
C PARAMETRES D ENTREE:
C --------------------
C NCODST : 0 SI LA MATRICE A EST DIAGONALE
C          1 SI LA MATRICE EST SYMETRIQUE PROFIL
C         -1 SI LA MATRICE EST NON-SYMETRIQUE PROFIL
C MU     : POINTEUR SUR CHAQUE COEFFICIENT DIAGONAL
C A      : MATRICE PROFIL  D ORDRE NTDL( CF S.D MUA)
C X      : TABLEAU(NDSM,NTDL) A MULTIPLIER PAR A
C
C PARAMETRES DE SORTIE
C --------------------
C Y      : TABLEAU(NDSM,NTDL)
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: A.PERRONNET LAN189 PARIS SEPTEMBRE 1977
C ......................................................................
      DIMENSION MU(*),A(*),X(NDSM,*),Y(NDSM,*)
      DOUBLE PRECISION A, X, Y, DDOT
C
C     AIGUILLAGE SELON NCODST
C     -----------------------
C
      IF(NCODST.EQ.0) GOTO 40
C
C     INITIALISATION A 0 DU TAXLEAU Y
C     --------------------------------
C
         DO 11 J=1,NTDL
              DO 12 I=1,NDSM
              Y(I,J)=0.
   12         CONTINUE
   11    CONTINUE
C
 40      CONTINUE
C
      IF (NCODST .GT. 0) THEN
C
C     A SYMETRIQUE . MU PAR D.L
C     ------------------------
C     
         DO 21 I=1,NTDL
            N= MU(I+1)-MU(I)
            JMIN = I - N + 1
            DO 21 NDS = 1,NDSM
               Y(NDS,I) = DDOT(N,X(NDS,JMIN),NDSM,A(MU(I)+1),1)
               CALL DAXPY(N-1,X(NDS,I),A(MU(I)+1),1,Y(NDS,JMIN),NDSM)
 21            CONTINUE
C
      ELSE IF (NCODST .LT. 0) THEN
C
C      A NON-SYMETRIQUE . MU PAR D.L
C      -----------------------------
C
         DO 31 I=1,NTDL
            N= (MU(I+1)-MU(I)-1)/2
            JMIN = I - N
            DO 31 NDS = 1,NDSM
               Y(NDS,I) = DDOT(N+1,X(NDS,JMIN),NDSM,A(MU(I)+N+1),1)
               CALL DAXPY(N,X(NDS,I),A(MU(I)+1),1,Y(NDS,JMIN),NDSM)
 31            CONTINUE
C
      ELSE 
C
C      A  DIAGONALE
C      ------------
C
         DO 41 I=1,NTDL
            DO 41 NDS=1,NDSM
               Y(NDS,I)=A(I)*X(NDS,I)
   41    CONTINUE
C
      ENDIF
C
      RETURN
      END
