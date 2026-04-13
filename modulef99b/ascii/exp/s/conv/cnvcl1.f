      SUBROUTINE CNVCL1(M,NOMFIC,NFMAIL,NIMAIL,ICONST,NTYP,VAL,DVAL,
     +                  CVAL,NFDATA,NBFR,NOFR,IMIXTE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : AIDE POUR REMPLIR LE TABLEAU NOFR(3,*)   ( COBDXX )
C  ---   A PARTIR DES INFORMATIONS CONTENUES DANS LA SD MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,NOMFIC,NIMAIL : LE SUPER TABLEAU ,LA SD MAIL
C  NTYP,..         : MNEMOS HABITUELS
C  NFDATA          : LE FICHIER QUE L'ON REMPLIT
C  OUT :
C  ---
C  IMIXTE      : PRESENCE OU NON D'ELEMENTS MIXTES
C                = 0 PAS D'ELEMENTS MIXTES
C                > 0 PRESENSCE DE IMIXTES TYPES D'ELEMENTS MIXTES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEURS : PL GEORGE  INRIA . 1987
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  ...................................................................
      COMMON/UNITES/LECTEU,IMPRIM,FILUNI(30)
      DIMENSION M(*),NOFR(  *),VAL(*)
      DOUBLE PRECISION DVAL(*)
      COMPLEX CVAL(*)
      CHARACTER*4 OUINON,NOMMNE,NOMFIC*72,NOMINC*16
      LOGICAL ITEST,ISORT
      COMMON/ALMAIL/NEMAIL(1),NILMAI(3,0:21)
C
C    ------   RECUPERER LA SD MAIL   ------
      CALL TRUNIT(NFMAIL)
      CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NEMAIL,67,NCMAIL,ICMAIL)
C
C    RECHERCHE SI ON TRAITE DES ELEMENTS MIXTES
C
      CALL RECMIX(M,NILMAI,IMIXTE)
C
C
C    LES TABLEAUX INTERESSANTS SONT : MAI2 3 4 5 6 7 ET 8.
C    ------------------------------
      IAMAI2 = NILMAI(2,2)
      NINCFV = M( IAMAI2 + 1 )
      NNR    = M( IAMAI2 + 3 )
      NTYNOE = M( IAMAI2 + 4 )
C
C
      IAMAI4 = NILMAI(2,4)
      IAMAI5 = NILMAI(2,5)
      IAMAI6 = NILMAI(2,6)
      IAMAI7 = NILMAI(2,7)
      IAMAI8 = NILMAI(2,8)
C
      IATAB = 0
C     !!!!!!  SI MNEMO CHANGE , L26 AUSSI   !!!!!!
      L26   = 26
      LONGT = L26 * NINCFV
      CALL READRE(1,'CNVB',IATAB,LONGT,M,NRET)
      DO 1 J=1,LONGT
         M(IATAB+J-1) = 0
    1 CONTINUE
C
      KK = 0
      JJ = 0
      DO 4 I=1,NTYNOE
         NI = M( IAMAI5 + I - 1 )
         DO 3 J=1,NI
            NO   = M( IAMAI6 + J + JJ - 1 )
            NBRE = M( IAMAI7 + J + JJ - 1 )
            DO 2 K=1,NBRE
               NOM = M( IAMAI8 + K + KK - 1 )
               M( IATAB + L26*(NO-1) + NOM - 1 ) = 1
    2       CONTINUE
            KK = KK + NBRE
    3    CONTINUE
         JJ = JJ + NI
    4 CONTINUE
C
      NBFR   = 0
      DO 9 IREF=1,NNR
   51    CONTINUE
         WRITE(IMPRIM,130) IREF
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF ( ISORT ) GO TO 51
         IF ( .NOT. ITEST ) GO TO 9
         DO 8 I=1,NINCFV
            WRITE(NOMINC,'(4A4)') (M(IAMAI4+4*(I-1)+J-1),J=1,4)
    5       CONTINUE
            WRITE(IMPRIM,100) NOMINC
            CALL LIBMAJ(OUINON)
            CALL REPONS(OUINON,ITEST,ISORT)
            IF ( ISORT ) GO TO 5
            IF ( ITEST ) THEN
               CALL LONGTM(M,IATAB,L26,NBRE)
               DO 7 K=1,L26
                  IF ( M(IATAB+L26*(I-1)+K-1) .EQ. 1 ) THEN
                     INTER  = MNEMO(K,NOMMNE,0)
                     IF ( NBRE .NE. 1 ) THEN
    6                   CONTINUE
                        WRITE (IMPRIM,110) NOMMNE
                        CALL LIBMAJ(OUINON)
                        CALL REPONS(OUINON,ITEST,ISORT)
                        IF ( ISORT ) GO TO 6
                     ELSE
                        WRITE (IMPRIM,210) NOMMNE
                        ITEST = .TRUE.
                     END IF
                     IF ( ITEST ) THEN
                        NBFR = NBFR + 1
                        NOFR(3*NBFR-2) = IREF
                        NOFR(3*NBFR-1) = I
                        NOFR(3*NBFR  ) = INTER
                        IF ( ICONST .EQ. 1 ) THEN
                           WRITE (IMPRIM,170) NTYP,NOMMNE
                           IF ( NTYP .EQ. 2 ) THEN
                              CALL LIBRSP(VAL(NBFR))
                           ELSE IF ( NTYP .EQ. 5 ) THEN
                              CALL LIBRDP(DVAL(NBFR))
                           ELSE IF ( NTYP .EQ. 6 ) THEN
                              CALL LIBCSP(CVAL(NBFR))
                           END IF
                        END IF
                     END IF
                  END IF
    7         CONTINUE
            END IF
    8    CONTINUE
    9 CONTINUE
      CALL TUER('CNVB',M)
C
C    REMPLIR NFDATA POUR LE TABLEAU NOFR
C    -----------------------------------
      IF (IMIXTE .GT. 0) ICONST = - ICONST
      IF(NBFR .GT. 0) THEN
        NBFR3 = 3 * NBFR
        WRITE (NFDATA,505) ICONST,NBFR,NTYP
        WRITE (NFDATA,510) (NOFR(K),K=1,NBFR3)
C       VAL OU DVAL OU CVAL SI ICONST = 1
        ICONST =ABS(ICONST)
        IF ( ICONST .EQ. 1 ) THEN
           IF ( NTYP .EQ. 2 ) THEN
               WRITE (NFDATA,515) (VAL(I),I=1,NBFR) 
           ELSE IF ( NTYP .EQ. 5 ) THEN
               WRITE (NFDATA,525) (DVAL(I),I=1,NBFR) 
           ELSE IF ( NTYP .EQ. 6 ) THEN 
               WRITE (NFDATA,535) (CVAL(I),I=1,NBFR)
           END IF
        END IF
      ELSEIF(NBFR .EQ. 0) THEN
        ICONST = 0
        WRITE (NFDATA,505) ICONST,NBFR,NTYP
        WRITE (IMPRIM,250)
      END IF
C
      CLOSE (NFMAIL)
      NFMAIL = 0
C
C 130 FORMAT(' -- RESTRICT THE D.O.F. ON REFERENCE ',I6,' (YES-NO) ?')  #GB
C 110 FORMAT(' -- RESTRICT ITS MNEMONIC : ',A,' (YES-NO) ? ')           #GB
C 210 FORMAT(' ** RESTRICTION OF THE MNEMONIC : ',A)                    #GB
C 100 FORMAT(' -- RESTRICT THE VARIATIONAL UNKNOWN : ',A,               #GB
C    +       ' (YES-NO) ? ')                                            #GB
C 170 FORMAT(' -- PRESCRIBED VALUE ( TYPE ',I6,' ) FOR ',A,' ? ')       #GB
C 250 FORMAT(' ** WARNING CNVCL1 : FREE D.O.F. ')                       #GB
C 505 FORMAT(3I6,T40,'$ ICONST  NBFR  NTYP')                            #GB
C 510 FORMAT(2I6,2X,A4,T40,'$ REF   VARIATIONAL UNKN.  MNEMO ')         #GB
C 515 FORMAT(1X,G15.7,T40,'$ VALUE ')                                   #GB
C 525 FORMAT(1X,D15.7,T40,'$ VALUE ')                                   #GB
C 535 FORMAT(1X,G15.7,2X,G15.7,T40,'$ VALUE ')                          #GB
C
  130 FORMAT(' -- BLOQUER DES D.L. SUR LA REFERENCE ',I6,' (OUI-NON) ?')#F
  110 FORMAT(' -- BLOQUER SON MNEMONIQUE : ',A,' (OUI-NON) ? ')         #F
  210 FORMAT(' ** BLOCAGE DE SON MNEMONIQUE : ',A)                      #F
  100 FORMAT(' -- BLOQUER L''INCONNUE VARIATIONNELLE : ',A,             #F
     +       ' (OUI-NON) ? ')                                           #F
  170 FORMAT(' -- VALEUR DU BLOCAGE ( TYPE ',I6,' ) POUR ',A,' ? ')     #F
  250 FORMAT(' ** WARNING CNVCL1 : PAS DE BLOCAGE DE D.L. ')            #F
  505 FORMAT(3I6,T40,'$ ICONST  NBFR  NTYP')                            #F
  510 FORMAT(2I6,2X,A4,T40,'$ REF   INC.VARIATIONNELLE  MNEMO ')        #F
  515 FORMAT(1X,G15.7,T40,'$ VALEUR ')                                  #F
  525 FORMAT(1X,D15.7,T40,'$ VALEUR ')                                  #F
  535 FORMAT(1X,G15.7,2X,G15.7,T40,'$ VALUE ')                          #F
C
      RETURN 
      END
