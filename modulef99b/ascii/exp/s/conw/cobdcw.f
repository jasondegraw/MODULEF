      SUBROUTINE COBDCW(M,DM,CM,VALCLR,VALCLD,VALCLC)
C ++===+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE COBDC1
C +++++===++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C MODIFICATIONS POUR PRISE EN COMPTE DES RELATIONS LINEAIRES COMPLEXES :
C TECHSONIC      TEL : 93 74 94 71              1994 
C ++++++++===+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      CHARACTER*72 NOMFIC,NOMPRO*20
      DIMENSION M(*),NZMAIL(67),NZMPLR(19)
      DOUBLE PRECISION DM(*),VALCLD
      COMPLEX CM(*),VALCLC
      LOGICAL FONINT
      PARAMETER(NMTRL0 = 50, NBRL0 = 20)
      EXTERNAL VALCLR,VALCLD,VALCLC
C
      WRITE (IMPRIM,100)
      FONINT = .FALSE.
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVCOB(M,NOMFIC)
C ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' .AND. NOMPRO(1:3) .NE. 'END' ) THEN
    2     WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE (IMPRIM,300)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         IEMAIL = 1
         CALL LIBCAR(NOMFIC)
         CALL TRUNIT (NFMAIL)
         CALL LIBENT(NIMAIL)
         CALL OUVRIS(NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
C
         CALL LIBCAR(NOMFIC)
         CALL LIBENT(NIBDCL)
         CALL LIBENT(NTBDCL)
         CALL TRUNIT (NFBDCL)
         CALL OUVRIS(NFBDCL,NOMFIC,'UNFORMATTED',0)
C
         CALL LECTU3(1,ICONST,NBFR,NTYP)
         IMIXTE = 0
         IF (ICONST .LT. 0) THEN
            IMIXTE = 1
            ICONST = ABS(ICONST)
         ENDIF
         CALL TYPMOT(NTYP,NBREMO)
         NFCOOR = 0
         NICOOR = 0
         IECORN = 0
C
         IF(NBFR .GT. 0) THEN
C           TABLEAU NOFR( 3,NBFR )
            CALL READRE(1,':NOF',IANOFR,3*NBFR,M,NSORTI)
            DO 4 I=1,NBFR
               J1 = I
               J2 = NBFR + I
               J3 = 2 * NBFR + I
               CALL LIBENT( M(IANOFR+J1-1) )
               CALL LIBENT( M(IANOFR+J2-1) )
               CALL LIBHOL( M(IANOFR+J3-1) )
    4       CONTINUE
            IF ( ICONST .EQ. 1 ) THEN
C              TABLEAU ':VAL' (VALEUR DE BLOCAGE)
               IAVAL = 0
               LONG  = NBFR * NBREMO
               CALL READRE(NTYP,':VAL',IAVAL,LONG,M,NSORTI)
               CALL LECTUT(NTYP,M(IAVAL),LONG)
               IF (IMIXTE .NE. 0) THEN
                 CALL LIBCAR(NOMFIC)
                 CALL TRUNIT (NFCOOR)
                 CALL LIBENT(NICOOR)
                 CALL OUVRIS(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0)
               ENDIF
            ELSEIF( ICONST .EQ. 2 ) THEN
               CALL LIBENT(IFONC)
               CALL LIBCAR(NOMFIC)
               CALL LIBENT(NICOOR)
               CALL TRUNIT (NFCOOR)
               CALL OUVRIS(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0)
               CALL LIBENT(IECORN)
              IF ( IECORN .NE. 0 ) THEN
                 NFCORN = 0
                 NTCORN = 0
                 NICORN = MOD(NICOOR+1, 36)
                 CALL CORNOE(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFCORN,NICORN
     +                       ,NTCORN)
              END IF
              IF ( IFONC .NE. 0 ) THEN
                 CALL LIBENT(LCOU)
                 CALL FONINI(M,500+100*LCOU,ICODE)
                 IACOU = 0
                 NCOU  = ICHAR4(':COU')
                 CALL READRE(1,':COU',IACOU,LCOU,M,IRET)
                 CALL FONDEN(M,M(IACOU),LCOU,ICODE)
                 FONINT = .TRUE.
                 IF ( ICODE .NE. 0 )THEN
                    WRITE(IMPRIM,1000)
                    CALL ARRET(1000)
                 END IF 
              END IF
            END IF
         END IF
C
         NFNDL1 = 0
         NINDL1 = 0
         CALL LIBENT(IENDL1)
         IF ( IENDL1 .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'UNFORMATTED',0)
C        ------  CONDL1       ------
            ND      = 0
            NNPSEG  = 10000
            CALL NIVLIB(M,'NDL1',NINDL1,1)
            CALL CONDL1(M,NNPSEG,NFMAIL,NIMAIL,NFNDL1,NINDL1,LNOET,
     +                  NNOMAX,ND,NDLMAX)
         END IF
C
         IETYNO = 0
         NFTYNO = 0
         NITYNO = 0
C
         IEMPLR = 0
         NFMPLR = 0
         NIMPLR = 0
C
         NOPFI = 0
C -------------------------------------------
C - CONDITIONS LIMITES EN RELATION LINEAIRE -
C -------------------------------------------
         NCLRL = 0
         IATA5 = 1
         IATA6 = 1
         CALL LIBENT(IECLRL)
         IF(IECLRL .EQ. -1) THEN
C---CAS DE SOUS-PROGRAMME UTILISATEUR
           NCLRL = -1
           IF(ICONST.NE. 2) THEN
              CALL LIBCAR(NOMFIC)
              CALL LIBENT(NICOOR)
              CALL TRUNIT (NFCOOR)
              CALL OUVRIS(NFCOOR,NOMFIC,'OLD,UNFORMATTED',0)
              CALL LIBENT(IECORN)
              IF ( IECORN .NE. 0 ) THEN
                NFCORN = 0
                NTCORN = 0
                NICORN = MOD(NICOOR+1, 36)
                CALL CORNOE(M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NFCORN,NICORN
     +                      ,NTCORN)
              END IF
            END IF
         ELSE IF ( IECLRL .EQ. 1 ) THEN
C -------------------------------------------
C  RELATIONS LINEAIRES ENTREES A LA MAIN  --
C  ANCIEN FICHIER DE COMMANDE
C -------------------------------------------
           CALL LIBENT(NCLRL)
           CALL LIBENT(NMTRL)
           LONG  = ( 2*NMTRL + 1 ) * NCLRL
           CALL READRE(1,':TA5',IATA5,LONG,M,NSORTI)
           IND = 0
           LONG6 = 0
           DO 5 I=1,NCLRL
               IND = IND + 1
               CALL LIBENT( M(IATA5+IND-1) )
               LONG6 =  LONG6 + M(IATA5+IND-1) + 1
               DO 11 J=1 , 2*M(IATA5+IND-1) 
                  IND = IND + 1
                  CALL LIBENT( M(IATA5 +IND-1) )
   11          CONTINUE
    5      CONTINUE
           CALL READRE(1,':TA5',IATA5,IND,M,NSORTI)
           LONG  = LONG6
           CALL READRE(NTYP,':TA6',IATA6,LONG*NBREMO,M,NSORTI)
           DO 7 I=1,LONG6
              CALL LECTUT(NTYP,M(IATA6 + (I-1)*NBREMO),NBREMO)
    7      CONTINUE
         ELSE IF ( IECLRL .EQ. 2 ) THEN
C ------------------------------------------------
C  RELATIONS LINEAIRES PAR PLAN DE SYMETRIE OU ISO
C ------------------------------------------------
C RESTAURATION DE LA MAIL
            CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,NCMAIL,ICMAIL)
            IAMAI2 = M(ICMAIL + 8)
            NDIM = M(IAMAI2)
            NDSR = M(IAMAI2 + 3)
            IAMAI7 = NZMAIL( 24 )
C 
            CALL LIBENT(NBCAS)
C---ADRESSAGE DE TABLEAU UTILE: POUR MAJORER LEUR LONGUEUR ON
C--- CONSTRUIT LE SD MPLR POUR OBTENIR LE NOMBRE DE NOEUDS REFERENCES
            IF (IEMPLR.EQ.0) THEN
               IEMPLR = 1
               CALL READRE(1,':RF0',IARF0,NDSR,M,ICODE)
               DO 70 KK=1,NDSR
 70               M(IARF0+KK-1) = KK
               CALL CALMAI(M,M(IARF0),NDSR,NTYP,NFMAIL,NIMAIL,
     +                NFNDL1,NINDL1,NFMPLR,NIMPLR,0)
               CALL INICSD(M,'MPLR',NIMPLR,NZMPLR,19,NC,IC)
               CALL TUER(':RF0',M)
            ELSE
               CALL SDREST(M,'MPLR',NFMPLR,NIMPLR,NZMPLR,19,NC,IC)
            END IF
            IAMPL2 = NZMPLR( 9 )
            NOEFF = M( IAMPL2 + 4 )

C  :TA5 (LONGUEUR MAJOREE) INFOS RELATIVES AUX RELATIONS LINEAIRES : 
C M(IATA5) : NT1,ND(1),DL(1),.,ND(NT1),DL(NT1),.,NTNRL,ND(1),.,DL(NTNRL)
C   NT1..NTNRL : NOMBRES DE TERMES DES RELATIONS LINEAIRES
C   ND(I),DL(I) : NUMEROS DES NOEUDS ET DES DL DU TERME I DE LA RL
            LONG  = (1+2*NMTRL0)*NBRL0 + (1+8*NOEFF)*NBCAS
            CALL READRE(1,':TA5',IATA5,LONG,M,NSORTI)
C
C  :TA6 (LONGUEUR MAJOREE) LISTE DES COEFFICIENTS DES RL
C  (LE 1ER ETANT LE SECOND MEMBRE)
            LONG  = ((NMTRL0+1)*NBRL0+4*NOEFF*NBCAS)*NBREMO
            CALL READRE(NTYP,':TA6',IATA6,LONG,M,NSORTI)
C
C---NCPT5 : NBRE DE MOTS UTILISES DE :TA5 (INCREMENTE)
C---NCPT6 :                          :TA6
C---NMTRL : NBRE MAXIMAL DE TERMES DES R.L. 
            NCPT5 = 0
            NCPT6 = 0
            NMTRL = 0
C---BOUCLE SUR LES RELATIONS LINEAIRES            
            DO 15 KI=1,NBCAS 
              CALL LIBENT(NCLRL1)
              IF (NCLRL1.EQ.-1 .OR. NCLRL1.EQ.-2) THEN
C---CAS DE PLAN DE SYM OU EQUIPOTENETIELLE
                 CALL COBDC2(M,NFMAIL,NIMAIL,NFNDL1,NINDL1,
     +                        IETYNO,NFTYNO,NITYNO,IEMPLR,NFMPLR,NIMPLR,
     +                        NTYP,M(IATA5+NCPT5),M(IATA6+NCPT6),
     +                        M(IATA6+NCPT6),M(IATA6+NCPT6),
     +                        NCLRL1,NCPT5,NCPT6,NMTRL1)
              ELSE IF (NCLRL1.GT.0) THEN
                 M(IATA5+ NCPT5) = NCLRL1 
                 DO 13 J=2 , 2*M(IATA5+ NCPT5) + 1
                    CALL LIBENT( M(IATA5 + (J-1) + NCPT5))
 13              CONTINUE
                 I1 = IATA6 + NCPT6
                 CALL LECTUT(NTYP,M(I1),NBREMO)
                 DO 16 J=1 , M(IATA5+NCPT5)
                    I2 = I1 + J*NBREMO
                    CALL LECTUT(NTYP,M(I2),NBREMO)
   16            CONTINUE
                 NCPT6 = (M(IATA5+NCPT5)+1)*NBREMO + NCPT6
                 NCPT5 = (2*M(IATA5+NCPT5)+1) + NCPT5
                 NCLRL1 = 1
              END IF
              NCLRL = NCLRL + NCLRL1
              NMTRL = MAX(NMTRL0,NMTRL1)
   15       CONTINUE 
            CALL READRE(1,':TA5',IATA5,NCPT5,M,NSORTI)
            CALL READRE(NTYP,':TA6',IATA6,NCPT6*NBREMO,M,NSORTI)
         END IF

         IF ( IECORN .EQ. 0 ) THEN
            NFCORR = NFCOOR
            NICORR = NICOOR
         ELSE
            NFCORR = NFCORN
            NICORR = NICORN
         END IF
         CALL COBDC1(M,ICONST,NBFR,M(IANOFR),NTYP,M(IAVAL),NCLRL,
     +         NMTRL,IATA5,IATA6,IEMAIL,NFMAIL,NIMAIL,IETYNO,
     +         NFTYNO,NITYNO,IEMPLR,NFMPLR,NIMPLR,NFNDL1,NINDL1,
     +         NFCORR,NICORR,NFBDCL,NIBDCL,NTBDCL,NOPFI,FONINT,
     +         VALCLR,VALCLD,VALCLC)
         CALL IMBDCL(M,NFBDCL,NIBDCL,IMPRE)
         CALL TUER(':TA5',M)
         CALL TUER(':TA6',M)
         CLOSE(NFDATA)
         CLOSE(NFMAIL)
         IF ( ICONST .EQ. 2 ) CLOSE(NFCOOR)
         CLOSE(NFBDCL)
         IF ( IENDL1 .NE. 0 ) CLOSE(NFNDL1)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:3) .EQ. 'END' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
         GO TO 1
      END IF
      GO TO 1
C
C 100 FORMAT(1X,16('*')/' EXECUTING COBDC1 : ( BOUNDARY CONDITIONS )'   #GB
C    +      /1X,16('*')/)                                               #GB
C 110 FORMAT(' %% ERROR COBDCW: WRONG RESPONSE - TRY AGAIN')            #GB
C 130 FORMAT(/' -- CREATE THE DATA  =-=  EXECUTE MODULE (DATA ',        #GB
C    +       'EXISTING)  =-=  END  =-=  ?'/4X,'-',21X,'-',36X,'---',/)  #GB
C 140 FORMAT(' -- NAME OF DATA FILE ? ')                                #GB
C 300 FORMAT(' -- PRINT PARAMETER FOR THIS D.S. ? ')                    #GB
C1000 FORMAT(' %% ERROR COBDCW : ICODE <> 0')                           #GB
C
  100 FORMAT(1X,15('*')/' APPEL DE COBDC1 : ( CONDITIONS LIMITES )'     #F
     +      /1X,15('*')/)                                               #F
  110 FORMAT(' %% REPONSE INCORRECTE')                                  #F
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',     #F
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)    #F
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')             #F
 1000 FORMAT(' %% ERREUR COBDCW : ICODE <> 0 ')                         #F
  300 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SD ? ')                 #F
C
      END
