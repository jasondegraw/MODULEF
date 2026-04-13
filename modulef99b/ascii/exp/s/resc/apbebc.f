      SUBROUTINE APBEBC(NCODST,MU,A,X,NDSM,NTDL,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                          UTILITAIRE APBEBC
C                          -----------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT:
C ----
C     Y=A*X  Y,X TABLEAUX (NDSM,NTDL)  A MATRICE PROFIL SYMETRIQUE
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
C B      : TABLEAU(NDSM,NTDL) A MULTIPLIER PAR A
C
C PARAMETRES DE SORTIE
C --------------------
C Y      : TABLEAU(NDSM,NTDL)
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58  
C......................................................................
      COMPLEX A,X,Y
      DIMENSION MU(*),A(*),X(NDSM,*),Y(NDSM,*)
C
C     AIGUILLAGE SELON NCODST
C     -----------------------
C
      IF(NCODST.EQ.0) GOTO 40
C
C     INITIALISATION A 0 DU TABLEAU Y
C     --------------------------------
C
      CALL AZEROC(1,NTDL,NDSM,Y)
C
      IF(NCODST) 30,40,20
C
C     A SYMETRIQUE . MU PAR D.L
C     ------------------------
C
   20 JA=0
           DO 21 J=1,NTDL
           JMI=MU(J+1)-MU(J)
           IF(JMI.LE.1) GOTO 22
           I=J-JMI
           JMI=JMI-1
                DO 23 JD=1,JMI
                JA=JA+1
                I=I+1
                      DO 24 NDS=1,NDSM
                      Y(NDS,J)=Y(NDS,J)+A(JA)*X(NDS,I)
                      Y(NDS,I)=Y(NDS,I)+A(JA)*X(NDS,J)
   24                 CONTINUE
   23           CONTINUE
   22      JA=JA+1
                 DO 25 NDS=1,NDSM
                 Y(NDS,J)=Y(NDS,J)+A(JA)*X(NDS,J)
   25            CONTINUE
   21      CONTINUE
       RETURN
C
C      A NON-SYMETRIQUE . MU PAR D.L
C      -----------------------------
C
   30       DO 31 I=1,NTDL
            MUI=MU(I)
            IH=(MU(I+1)-MUI)/2
            IF(IH.EQ.0) GOTO 34
            MUJ=MUI+IH
            ILI=I-IH
                 DO 32 J=1,IH
                 IMUI=MUI+J
                 JMUJ=MUJ+J
                      DO 33 NDS=1,NDSM
                      Y(NDS,I)=Y(NDS,I)+A(IMUI)*X(NDS,ILI)
                      Y(NDS,ILI)=Y(NDS,ILI)+A(JMUJ)*X(NDS,I)
   33                 CONTINUE
                 ILI=ILI+1
   32            CONTINUE
C
   34            DO 35 NDS=1,NDSM
                 Y(NDS,I)=Y(NDS,I)+A(MU(I+1))*X(NDS,I)
   35            CONTINUE
   31       CONTINUE
      RETURN
C
C      A  DIAGONALE
C      ------------
C
   40       DO 41 I=1,NTDL
                  DO 42 NDS=1,NDSM
                  Y(NDS,I)=A(I)*X(NDS,I)
   42             CONTINUE
   41       CONTINUE
C
      END
