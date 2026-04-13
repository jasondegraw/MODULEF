      SUBROUTINE COMACW(M,FFRONT)
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE COMACO
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20,CHAR4*4
      LOGICAL ITEST,ISORT,FONINT
      EXTERNAL FFRONT
      DIMENSION ICODEL(100),NOSDC(100),NOSC(100),NOLC(100),M(*)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
C
      WRITE (IMPRIM,100)
C
C  APPEL DU MODULE COMACO  = >  S.D. MAIL ET COOR
C  ----------------------------------------------
C
C     COMPTEUR DE PASSAGE
      IPASS = 0
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
C     ------  CREER LE FICHIER DES DONNEES  ------
         CALL CNVCOM(M,NOMFIC)
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END' ) THEN
C     ------  CE FICHIER EXISTE DEJA  ------
         IF (IPASS .GT. 0) CALL INITIS(M,M(1),0,0)
         IPASS = IPASS + 1
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         REWIND NFDATA
         WRITE (IMPRIM,300)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C     LECTURE SUR 37 DES DONNEES
C     --------------------------
C
C     DEFINITION DES COURBES INTERNES OU FRONTALIERES
C     -----------------------------------------------
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,FONINT,ISORT)
         IF (ISORT) CALL ARRET(87)
         IF (.NOT. FONINT) GO TO 50
         CALL LIBENT(III)
         LCOMAX = 99
         CALL FONINI(M,500+100*LCOMAX,ICODE)
         IF ( ICODE .GT. 0 ) GO TO 112
         NCOU  = ICHAR4(':COU')
         IACOU = 0
         LCOU  = LCOMAX
         CALL READRE(1,CHAR4(NCOU),IACOU,LCOMAX,M,IRET)
         DO 111 I = 1,LCOMAX
            M(IACOU-1+I) = -1
  111    CONTINUE
         CALL FONDEN(M,M(IACOU),LCOMAX,ICODE)
         IF ( ICODE .EQ. 0 ) GO TO 50
  112    STOP
C
   50    CALL LECTU3(1,NDIM,NDSD,NBSDC)
         IF ( NBSDC .NE. 0 ) CALL LECTUT(1,NOSDC,NBSDC)
         NBSC = 0
         IF ( NDIM .EQ. 2 ) GO TO 5
            CALL LECTU2(1,NNR,NBSC)
            IF ( NBSC .NE. 0 ) CALL LECTUT(1,NOSC,NBSC)
    5    CONTINUE
         CALL LECTU2(1,NNR,NBLC)
         IF ( NBLC .NE. 0 ) CALL LECTUT(1,NOLC,NBLC)
C
C  ENTREE DES DONNEES PAR LA BIBLIOTHEQUE
C  --------------------------------------
         IDTECA   = 0
         CALL LIBHOL(NOMBIB)
C
C
         I = 1
         DO 13 N=1,NDSD
            CALL LIBENT(NTYED)
            ICODEL(I) = NTYED
            I = I + 1
            DO 6 K=1,2*NTYED
               CALL LIBHOL(ICODEL(I))
               I = I + 1
    6       CONTINUE
            CALL LIBENT(NTYEC)
            ICODEL(I) = NTYEC
            I = I + 1
            IF ( NTYEC .EQ. 0 ) GO TO 12
               DO 7 K=1,2*NTYEC
                  CALL LIBHOL(ICODEL(I))
                  I = I + 1
    7          CONTINUE
   12       CONTINUE
   13    CONTINUE
C
C  AFFECTATION DE TOUS LES FICHIERS
C  --------------------------------
         CALL LIBCAR(NOMFIC)
         NFNOPO = 10
         CALL LIBENT(NINOPO)
         CALL TRUNIT (NFNOPO)
         CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         NFMAIL = 11
         CALL LIBENT(NIMAIL)
         CALL TRUNIT (NFMAIL)
         CALL OUVRIS(NFMAIL,NOMFIC,'UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         NFCOOR = 12
         CALL LIBENT(NICOOR)
         CALL TRUNIT (NFCOOR)
         CALL OUVRIS(NFCOOR,NOMFIC,'UNFORMATTED',0)
C
         CALL LECTU2(1,NTMAIL,NTCOOR)
C
         NPACD    = IINFO('GRAND')
         NDCSMC   = NPACD
         NOPOEX   = 1
         NOPFI    = 0
         CALL COMACO(M,NDIM,NDSD,NBSDC,NOSDC,NNR,NBSC,NOSC,NBLC,NOLC,
     +               IDTECA,NOMBIB,ICODEL,NOPOEX,NFNOPO,NINOPO,NFMAIL,
     +               NIMAIL,NTMAIL,NOPFI,NFCOOR,NICOOR,NTCOOR,NPACD,
     +               NDCSMC,FONINT,FFRONT)
         CALL IMMAIL(M,NFMAIL,NIMAIL,IMPRE)
         CALL IMCOOR(M,NFCOOR,NICOOR,IMPRE)
         CLOSE(NFDATA)
         CLOSE(NFNOPO)
         CLOSE(NFMAIL)
         CLOSE(NFCOOR)
         IF ( FONINT ) THEN
            CALL TUER(CHAR4(NCOU),M)
            CALL FONTER(M)
         END IF
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F'.OR. NOMPRO(1:3) .EQ. 'END' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
C
C 100 FORMAT(1X,16('*')/' EXECUTING COMACO : ( INTERPOLATION ) '        #GB
C    +      /1X,16('*')/)                                               #GB
C 110 FORMAT(' %% ERROR COMACW: WRONG RESPONSE - TRY AGAIN '/)          #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 140 FORMAT(' -- NAME OF THE DATA FILE ? ')                            #GB
C 300 FORMAT(' -- PRINT PARAMETER OF THE D.S. ? ')                      #GB
C
  100 FORMAT(1X,15('*')/' APPEL DE COMACO : ( INTERPOLATION ) '         #F
     +      /1X,15('*')/)                                               #F
  110 FORMAT(' %% REPONSE INCORRECTE '/)                                #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION DES S.D. ? ')                 #F
C
      END
