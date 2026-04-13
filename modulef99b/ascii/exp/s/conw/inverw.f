      SUBROUTINE INVERW(M,DM)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE INVERD : INVERSION MATRICE PAR GAUSS PIVOT TOTAL
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20
      INTEGER M(*)
      DOUBLE PRECISION DM(*),EPS
C
   68 FORMAT(/,1X,'*   MATRICE A INVERSER   *',/,1X,26('*'),/)
   69   FORMAT(6(1X,6E12.4E2,2X,/))
   70   FORMAT(/,1X,'*   MATRICE  INVERSE     *',/,1X,26('*'),/)
  100 FORMAT(1X,15('*')/' APPEL DE INVERD : INVERSION MATRICE (GAUSS',
     +                  ' PIVOT TOTAL) ',/1X,15('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
C
      IMPRIM = IINFO('I')
      WRITE (IMPRIM,100)
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVINV(M)
C ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
         WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT(NFDATA)
         CALL OUVRIS(NFDATA,NOMFIC,'OLD',0)
         CALL LECTEU(NFDATA)
C ------  LECTURE DES DONNEES SUR NFDATA
      CALL LIBENT(N)
      NDP = 2 * N
C            MATRICE A(N,N)
         IAMATA = 0
         CALL READRE(5,'MATA',IAMATA,NDP*NDP,M,NSORTI)
         IAMATA = (IAMATA+1)/2
         CALL AZEROD(N,N,1,DM(IAMATA))
      EPS = 1.D-15
      CALL LIBENT(NTYPE)
      IF(NTYPE .EQ. 1) THEN
        DO 4 I = 1 , N
        DO 3 J = I , N
          CALL LIBRDP( DM( IAMATA+(J-1)*N+I-1 ) )
          DM( IAMATA+(I-1)*N+J-1 ) = DM( IAMATA+(J-1)*N+I-1 )
    3   CONTINUE
    4   CONTINUE
      ELSE IF(NTYPE .EQ. 2) THEN
        DO 6 I = 1 , N-1
        DO 5 J = I+1 , N
          CALL LIBRDP( DM( IAMATA+(J-1)*N+I-1 ) )
          DM( IAMATA+(I-1)*N+J-1 ) = - DM( IAMATA+(J-1)*N+I-1 )
    5   CONTINUE
    6   CONTINUE
      ELSE IF(NTYPE .EQ. 3) THEN
        DO 8 I = 1 , N
        DO 7 J = 1 , N
          CALL LIBRDP( DM( IAMATA+(J-1)*N+I-1 ) )
    7   CONTINUE
    8   CONTINUE
      END IF
C IMPRESSIONS DE LA MATRICE
      WRITE(IMPRIM,68)
      DO 9 K = 1 , N
        WRITE(IMPRIM,69) (DM(IAMATA+J-1),J=K,N*N,N)
    9 CONTINUE
      CALL INVERD(M,DM,DM(IAMATA),N,IND,EPS)
      IF (IND .EQ. 0) THEN
C     --- IMPRESSIONS DE LA MATRICE
        WRITE(IMPRIM,70)
        DO 10 K = 1 , N
          WRITE(IMPRIM,69) (DM(IAMATA+J-1),J=K,N*N,N)
   10   CONTINUE
      ELSE IF (IND .EQ. 1) THEN
        WRITE(IMPRIM,*)'SUBROUTINE INVERT : PIVOT NUL'
        STOP
      END IF
         CLOSE(NFDATA)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
         GO TO 1
      END IF
      GO TO 1
      END
