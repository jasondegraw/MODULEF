      SUBROUTINE O7PREP(ELFQ2A,ELFQ2B,IDIMA,IDIMB,NPINUA,NPINUB)
C --------------------------------------------------------
C  PROGRAMMEUR : F HECHT INRIA 1985
C ----------------------------------------------------------------------
      IMPLICIT DOUBLE PRECISION (A-H,O-Z)
C ----------------------------------------------------------------------
C
C PROGRAMME P.G. 31 MAI  79 :
C IMPLANTE SUR MULTICS PAR L . LOTH : INRIA FEVRIER 1981
C
C               DEFINITION DE LA METHODE D''INTEGRATION
C              NUMERIQUE SUR LE QUADRANGLE DE REFERENCE
C
C *** PARAMETRES D''ENTREE :
C
C        IDIMA EST LA LONGUEUR FOURNIE POUR LE TABLEAU ELFQ2A
C        IDIMB --------------------------------------- ELFQ2B
C
C        NPINUA     NBRE DE PTS D''INTEGRATION POUR LE TABLEAU ELFQ2A
C                            ( 4 DANS LES DEUX CAS STANDARD )
C        NPINUB     NBRE DE PTS D''INTEGRATION POUR LE TABLEAU ELFQ2B
C                            ( 4 DANS LES DEUX CAS STANDARD )
C
C      ALPHAA,ALPHAB,GAMMAA,GAMMAB :
C        ALPHA  ABSCISSE DU 1ER PT D''INTEGRATION SUR LE SEGMENT( 0,1)
C        GAMMA  ABSCISSE DU 1ER PT D''INTEGRATION SUR LE SEGMENT(-1,1)
C        GAMMA= 1.-2*ALPHA
C
C *** PARAMETRES DE SORTIE :
C
C      ELFQ2A ET ELFQ2B DIFFERENT UNIQUEMENT PAR LE NBRE DE PT D''INT. :
C
C        ELFQ2 , TABLEAU RELATIF AUX ELEMENTS FINIS Q2
C                         DONT CHAQUE COLONNE EST RELATIVE A
C                         UN POINT D''INTEGRATION NUMERIQUE
C            CHAQUE COLONNE COMPRENDRA :
C                COORDONNEES DU POINT D''INTEGRATION NUMERIQUE
C                COEF: COEFFICIENT AFFECTE AU POINT
C                CODE (VALEUR ENTIERE)= 0 SI INT SUR L INTERIEUR
C                                                DU QUADRANGLE DE REF.
C                                       I SI INT SUR LE BORD N0 I
C                                                DU QUADRANGLE DE REF.
C                PUIS VALEURS DES FONCTIONS DE BASE AU POINT (9 REELS)
C                ---------------- DERIVEES DES FNS % A X     (9 REELS)
C                ---------------- DERIVEES DES FNS % A Y     (9 REELS)
C
C ----------
C      EXTERNAL MONCALL ,MONRTN
C      CHARACTER*6 PNOM
C      DATA PNOM/'O7PREP'/
C      CALL MONCALL(PNOM,12,900,50,17)
C ----------
C ----------------------------------------------------------------------
      DOUBLE PRECISION XELFA(2),YELFA(2),CELFA(2),ALPHAA,GAMMAA
      DOUBLE PRECISION XELFB(3),YELFB(3),CELFB(3),ALPHAB,GAMMAB
      DOUBLE PRECISION XPINUM,YPINUM,X,Y
      DOUBLE PRECISION ELFQ2A(31,IDIMA),ELFQ2B(31,IDIMB)
C
      DIMENSION X(3),Y(3)
      DIMENSION IP(3),IPP(3),KK(3),NUMERO(9)
      COMMON /UNITES/ NFLECT,NFPRT,NFKKK(30)
      INTEGER PINUM
      DATA IP/2,3,1/
      DATA IPP/3,1,2/
      DATA KK/2,-4,2/
      DATA NUMERO/1,8,4,5,9,7,2,6,3/
      DATA XELFA,YELFA,XELFB,YELFB/0.D0,1.D0,0.D0,1.D0,0.D0,0.5D0,1.D0,
     +                                                 0.D0,0.5D0,1.D0/
C
C
C INITIALISATION DES DONNEES
C **************************
C
C      IMPR=2       OPTIM
C      WRITE(NFPRT,100)
C
C
C CAS STANDARD POUR EXEC. ON PREND LES 4- ET 9- POINTS DE GAUSS
C *************************************************************
C
    3 NPINUA=4
      NPINUB=9
      IF(NPINUA.GT.IDIMA) GOTO 99
      IF(NPINUB.GT.IDIMB) GOTO 98
      GAMMAA=0.577350269189626D0
      GAMMAB=0.774596669241483D0
C      ALPHAA=(1.D0-GAMMAA)/2
C      ALPHAB=(1.D0-GAMMAB)/2
C
      CELFA(1)=0.5D0
      CELFA(2)=0.5D0
      CELFB(1)=0.5D0/0.18D1
      CELFB(2)=0.4D0/0.9D0
      CELFB(3)=0.5D0/0.18D1
C
      INDICE=0
            DO 700 I=1,2
            DO 700 J=1,2
            INDICE=INDICE+1
            ELFQ2A(1,INDICE)=(XELFA(I)-0.5D0)*GAMMAA+0.5D0
            ELFQ2A(2,INDICE)=(YELFA(J)-0.5D0)*GAMMAA+0.5D0
            ELFQ2A(3,INDICE)=CELFA(I)*CELFA(J)
  700       CONTINUE
C
      INDICE=0
            DO 750 I=1,3
            DO 750 J=1,3
            INDICE=INDICE+1
            ELFQ2B(1,INDICE)=(XELFB(I)-0.5D0)*GAMMAB+0.5D0
            ELFQ2B(2,INDICE)=(YELFB(J)-0.5D0)*GAMMAB+0.5D0
            ELFQ2B(3,INDICE)=CELFB(I)*CELFB(J)
  750       CONTINUE
C
C REMPLISSAGE DU TABLEAU ELFQ2A ****************************************
C
C BOUCLE SUR LES PTS D''INTEGRATION NUMERIQUE
C ******************************************
C
   10 DO 20 PINUM=1,NPINUA
C
C CALCUL INTERMEDIAIRE
C ********************
C
      XPINUM=ELFQ2A(1,PINUM)
      YPINUM=ELFQ2A(2,PINUM)
      X(1)=XPINUM
      Y(1)=YPINUM
      X(2)=XPINUM-0.5D0
      Y(2)=YPINUM-0.5D0
      X(3)=XPINUM-1.D0
      Y(3)=YPINUM-1.D0
C
C                 ********************************************
C       ********** FONCTIONS DE BASE DU Q2 ET LEURS GRADIENTS **********
C                 ********************************************
C
C FONCTIONS DE BASE
C *****************
C
      K=0
      DO 70 I=1,3
      DO 70 J=1,3
      K=K+1
      NUM=NUMERO(K)
      ELFQ2A(NUM+4,PINUM)=X(IP(I))*X(IPP(I))*KK(I)
     +                   *Y(IP(J))*Y(IPP(J))*KK(J)
C
C GRADIENTS DES FN. DE BASE
C *************************
C
      ELFQ2A(NUM+13,PINUM)=(X(IP(I))+X(IPP(I)))*KK(I)
     +                    *(Y(IP(J))*Y(IPP(J)))*KK(J)
      ELFQ2A(NUM+22,PINUM)=(Y(IP(J))+Y(IPP(J)))*KK(J)
     +                    *(X(IP(I))*X(IPP(I)))*KK(I)
   70 CONTINUE
   20 CONTINUE
C
C REMPLISSAGE DU TABLEAU ELFQ2B ****************************************
C
C BOUCLE SUR LES PTS D''INTEGRATION NUMERIQUE
C ******************************************
C
      DO 120 PINUM=1,NPINUB
C
C CALCUL INTERMEDIAIRE
C ********************
C
      XPINUM=ELFQ2B(1,PINUM)
      YPINUM=ELFQ2B(2,PINUM)
      X(1)=XPINUM
      Y(1)=YPINUM
      X(2)=XPINUM-0.5D0
      Y(2)=YPINUM-0.5D0
      X(3)=XPINUM-1.D0
      Y(3)=YPINUM-1.D0
C
C                 ********************************************
C       ********** FONCTIONS DE BASE DU Q2 ET LEURS GRADIENTS **********
C                 ********************************************
C
C FONCTIONS DE BASE
C *****************
C
      K=0
      DO 170 I=1,3
      DO 170 J=1,3
      K=K+1
      NUM=NUMERO(K)
      ELFQ2B(NUM+4,PINUM)=X(IP(I))*X(IPP(I))*KK(I)
     +                   *Y(IP(J))*Y(IPP(J))*KK(J)
C
C GRADIENTS DES FN. DE BASE
C *************************
C
      ELFQ2B(NUM+13,PINUM)=(X(IP(I))+X(IPP(I)))*KK(I)
     +                    *(Y(IP(J))*Y(IPP(J)))*KK(J)
      ELFQ2B(NUM+22,PINUM)=(Y(IP(J))+Y(IPP(J)))*KK(J)
     +                    *(X(IP(I))*X(IPP(I)))*KK(I)
  170 CONTINUE
  120 CONTINUE
C                             ********************
C
C IMPRESSION EVENTUELLE DES TABLEAUX
C **********************************
C
C      IF( IMPR.LT.2) GO TO 555
C      WRITE(NFPRT,110) ALPHAA,GAMMAA
C      WRITE(NFPRT,140)
C      WRITE(NFPRT,150)((ELFQ2A(I,PINUM),I=1,31),PINUM=1,NPINUA)
C      WRITE(NFPRT,110) ALPHAB,GAMMAB
C      WRITE(NFPRT,140)
C      WRITE(NFPRT,150)((ELFQ2B(I,PINUM),I=1,31),PINUM=1,NPINUB)
C  555 CONTINUE
C
C ----------
C      CALL MONRTN(PNOM)
C ----------
      RETURN
C
C DIFFERENTS MESSAGES D''ERREUR
C ****************************
C
   98 WRITE(NFPRT,520) NPINUA,IDIMA
      STOP
   99 WRITE(NFPRT,510) NPINUB,IDIMB
      STOP
  500 WRITE(NFPRT,501)
      STOP
C
C FORMATS
C *******
C
  100 FORMAT(1H1,15X,30('*'),' SOUS-PROGRAMME O7PREP ',30('*'),/////)
  110 FORMAT(1X,//,40X,10('*'),' ALPHA =',F7.3,',GAMMA =',F7.3,2X,
     +10('*'))
  140 FORMAT(1X,/////,49X,10('*'),' TABLEAU ELFQ2 ',10('*'),/,
     +7X,'X',6X,'Y',6X,'COEF',2X,'CODE',21X,'FNS DE BASE ET LEURS GRADIE
     +NTS',///)
  150 FORMAT((3X,3(F7.3,1X),'|',I2,'|   F   :',9(1X,F7.3),/,
     +                  27X,'|',2X,'| DF/DX :',9(1X,F7.3),/,
     +                  27X,'|',2X,'| DF/DY :',9(1X,F7.3),/))
  200 FORMAT(I4,D13.6,I4,D13.6)
  300 FORMAT(3D10.3)
  400 FORMAT(///,5X,'O7PREP   DONNEES',//,8X,'X',12X,'Y',10X,'COEF',13X,
     +'CODE',/,(/,3X,3(E10.3,3X),I10))
  501 FORMAT(' O7PREP, FIN DE FICHIER EN LECTURE TABLE D INTEGRATION')
  510 FORMAT(5X,'IDIMA PAS ASSEZ GRAND',/,5X,'NPINUA = ',I8,5X,'
     +IDIMA =',I8)
  520 FORMAT(5X,'IDIMB PAS ASSEZ GRAND',/,5X,'NPINUB = ',I8,5X,'
     +IDIMB =',I8)
      END
