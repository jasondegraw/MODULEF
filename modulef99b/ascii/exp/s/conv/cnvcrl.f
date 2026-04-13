      SUBROUTINE CNVCRL(M,NOMFIM,NFMAIL,NIMAIL,NFDATA,NTYP)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CREATION CONVERSATIONNELLE DU FICHIER DE DONNEES NECESSAIRE
C ---   POUR LES CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C        TROIS CAS DE RELATIONS LINEAIRES :
C         1ER CAS : GENERALE (COMME AVANT)
C         2E  CAS : U*NU = BETA
C                 AVEC : U    : VECTEUR DES DEPLACEMENTS
C                        NU   : UNE DIRECTION
C                        BETA : VALEUR DU PRODUIT SCALAIRE DES 2 
C                               VECTEURS
C         3E  CAS : U(NOEUD i)* ALPHA - U(NOEUD j)* BETA = 0
C                 AVEC : U    : VECTEUR CONSTITUE DES DIFFERENTS DDL 
C                               DU PB
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  ENTREES :
C  --------
C        M             : SUPER TABLEAU DE TRAVAIL
C        NFMAIL        : U.L. DE LA S.D. MAIL
C        NFDATA        : FICHIER DE DONNEES QUE L'ON REMPLIT
C        NTYP          : TYPE DES BLOCAGES
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : TECHSONIC   1994     TEL : 93 74 94 71 
C .....................................................................
      DIMENSION M(*),RNU(4),NZMAIL(67)
      CHARACTER*72 NOMFIM
      DOUBLE PRECISION DNU(4),DDD
      COMPLEX CNU(4),CCC
      CHARACTER*4 OUINON,NCASTXT(0:2)*30,CHAR4*4,MNEMOX*4,MESS*16
      DATA NCASTXT/'$ REL LIN GENERALE , NMTRL : $',                    #F
     +             '$ PLAN DE SYMETRIE , NCAS  : $',                    #F
     +             '$ EQUIPOTENTIELLE  , NCAS  : $'/                    #F
C     DATA NCASTXT/'$ GENERAL LIN REL  , NMTRL : $',                    #GB
C    +             '$ SYMETRY PLANE    , NCAS  : $',                    #GB
C    +             '$ EQUIPOTENTIAL    , NCAS  : $'/                    #GB
C
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,1020)
      CALL LIBMAJ(OUINON)
      IF (OUINON(1:1).EQ.'Y'.OR.OUINON.EQ.'O') IMPRE=MAX(IMPRE,3)
      
C---RESTAUR DE LA MAIL POUR INFO
      IF (NFMAIL .GT. 0) THEN
          CALL TRUNIT(NFMAIL)
          CALL OUVRIS(NFMAIL,NOMFIM,'OLD,UNFORMATTED',0)
      ENDIF
      CALL SDREST(M,'MAIL',NFMAIL,NIMAIL,NZMAIL,67,NC,IC)
      IAMAI2 = NZMAIL( 9 )
      NDIM   = M( IAMAI2 )
      NINCFV = M( IAMAI2 + 1 )
      IAMAI4 = NZMAIL( 15 )
      IAMAI7 = NZMAIL( 24 )
      IAMAI8 = NZMAIL( 27 )
C
      WRITE(IMPRIM,1030)
      CALL LIBENT(NBCAS)
      WRITE(NFDATA,2030) NBCAS

C---BOUCLE SUR LES RELATIONS LINEAIRES
      DO 1 KK = 1,NBCAS 
         IF (IMPRE.GE.3) WRITE(IMPRIM,3040)
 2       WRITE(IMPRIM,1040) KK
         CALL LIBENT(NCAS)
         IF (NCAS.EQ.-2) THEN
            NCX = 2
         ELSE IF (NCAS.EQ.-1) THEN
            NCX = 1
         ELSE IF (NCAS.GT.0 .AND. NCAS.LT.50 ) THEN
            NCX = 0
         ELSE
            GOTO 2
         END IF
         WRITE(NFDATA,'(1X,A,T40,I3)') NCASTXT(NCX),NCAS

         IF (NCAS.GT.0) THEN

C---CAS DE RELATION LINEAIRE GENERALE
C
C ECRITURE DANS NFDATA , POUR CHAQUE RELATION LINEAIRE, DE :
C     * NMTRL : LE NOMBRE MAX DE TERMES D'UNE RELATION LINEAIRE
C     * POUR I=1,NMTRL
C            ** LE NUMERO GLOBAL DU NOEUD
C            ** LE NUMERO GLOBAL DU DDL
C     * LE SECOND MEMBRE
C     * POUR I=1,NMTRL
C            ** LA VALEUR DU COEFF I DE LA RELATION LINEAIRE
C
            IF (IMPRE.GE.3) WRITE(IMPRIM,2050) NCAS
            DO 3 ITERM=1,NCAS
               WRITE(IMPRIM,1050) ITERM
               CALL LIBENT(NUNOE)
               CALL LIBENT(NUDL)
               WRITE(NFDATA,3050) NUNOE,NUDL,ITERM
 3          CONTINUE
            IF (IMPRE.GE.3) WRITE(IMPRIM,2060)
            DO 5 ITERM=1,NCAS+1
               WRITE(IMPRIM,1060) ITERM
               IF (NTYP.EQ.2) THEN
                CALL LIBRSP(XXX) 
                WRITE(NFDATA,3060) XXX,ITERM
               ELSE IF (NTYP.EQ.5) THEN
                CALL LIBRDP(DDD)
                WRITE(NFDATA,3060) DDD,ITERM
               ELSE IF (NTYP.EQ.6) THEN
                CALL LIBCSP(CCC)
                WRITE(NFDATA,3065) CCC,ITERM
               END IF
 5          CONTINUE

         ELSE

C---CAS DE PLAN DE SYM OU DE SURFACE EQUI: SAISIE DES REF
C
C ECRITURE DANS NFDATA DE :
C     * NBREF : LE NOMBRE DE NUMERO DE REFERENCE
C     * LA LISTE DES NUMEROS DE REFERENCE
C
            IF (NCAS.EQ.-1) THEN
               WRITE(IMPRIM,2070)
            ELSE IF (NCAS.EQ.-2) THEN
               WRITE(IMPRIM,2075)
            END IF
            IF (IMPRE.GE.3) WRITE(IMPRIM,2080)
            WRITE(IMPRIM,1080)
            CALL LIBENT(NBREF)
C--- :REF POUR STOCKER LES REFERENCES CONSIDEREES
            IAREF = 0
            LREF = NBREF
            CALL READRE(1,':REF',IAREF,LREF,M,NRET)
C--- LECTURE DES REFERENCES
            DO 10 I=1,NBREF
               WRITE(IMPRIM,1090) I
               CALL LIBENT(NREF)
               M(IAREF+I-1) = NREF
   10       CONTINUE 
            WRITE(NFDATA,3090) NBREF
            WRITE(NFDATA,3095) (M(IAREF+JJ-1),JJ=1,NBREF)
            CALL TUER(':REF',M)

            IF ( NCAS .EQ.-1) THEN
C---CAS : U.NU = BETA  -
C
C ECRITURE DANS NFDATA DE:
C     * NDIM  : ICI EST LE NBRE DE TERME DE LA REL LIN
C     * BETA, NU(1), ... , NU(NDIM)
C
               IF (IMPRE.GE.3) WRITE(IMPRIM,2100) NDIM+1
               WRITE(NFDATA,3100) NDIM+1
C---LECTURE DES COEF ET ECRITURE SUR NFDATA
               IF (NTYP.EQ.2) THEN
                  DO 12 I=1,NDIM+1
                     WRITE(IMPRIM,1100) I
 12                  CALL LIBRSP(RNU(I))
                  WRITE(NFDATA,3150) (RNU(JJ),JJ,JJ=1,NDIM+1)
               ELSE IF (NTYP.EQ.5) THEN
                  DO 14 I=1,NDIM+1
                     WRITE(IMPRIM,1100) I
 14                  CALL LIBRDP(DNU(I))
                  WRITE(NFDATA,3150) (DNU(JJ),JJ,JJ=1,NDIM+1)
               ELSE IF (NTYP.EQ.6) THEN
                  DO 16 I=1,NDIM+1
                     WRITE(IMPRIM,1100) I
 16                  CALL LIBCSP(CNU(I))
                  WRITE(NFDATA,3155) (CNU(JJ),JJ,JJ=1,NDIM+1)
               END IF

            ELSE IF ( NCAS.EQ.-2 ) THEN

C---CAS :  U(NOEUD1,DL) = U(NOEUD2,DL) POUR NOEUD1 ET NOEUD2 SUR LA
C---                          SURFACE CONSIDEREE
               IF (IMPRE.GE.3) THEN
                  WRITE(IMPRIM,2200)
C---AFFICHAGE DE L'INFO SUR LES INCONNUES VARIATIONNELLES
                  WRITE(IMPRIM,1010) 
                  III = IAMAI8
                  DO 100 IV=1,NINCFV
                     DO 105 JJ=1,4
 105                    MESS((JJ-1)*4+1:(JJ-1)*4+4) = 
     +                      CHAR4( M(IAMAI4+(IV-1)*4+JJ-1) )
                     WRITE(IMPRIM,1000) IV,MESS
                     NDLIV = M( IAMAI7 + IV - 1 )
                     WRITE(IMPRIM,2210) NDLIV
                     DO 110 IDL=1,NDLIV
                        ICODE = M(III+IDL-1)
                        CALL MNEMO(ICODE,MESS(1:4),0)
                        WRITE(IMPRIM,2220) IDL,MESS(1:4)
 110                 CONTINUE
                     III = III + NDLIV
 100              CONTINUE  
               END IF
               WRITE(IMPRIM,1200)
               CALL LIBENT(NUINC)
               CALL LIBCAR(MNEMOX)
               WRITE(NFDATA,3200) NUINC,MNEMOX
            END IF
         END IF
    1 CONTINUE
C
      CALL TUERSD(M,'MAIL',NIMAIL,1)
      IF (NFMAIL .GT. 0)  CLOSE (NFMAIL)
      NFMAIL = 0
C
 1020 FORMAT(1X,70('%')/,
     +       1X,'SAISIE INTERACTIVE DES DONNEES POUR CONDITIONS AUX',/
     +       1X,'LIMITES EN RELATIONS LINEAIRES',/,1X,70('%'),/,
     +       1X,'VOULEZ-VOUS DES INFOS DETAILLES ? ')
 1030 FORMAT(1X,'-- NB DE DIFFERENTS TYPES DE RL ? ')
 2030 FORMAT(1X,I3,T40,'$ NREL')
 3040 FORMAT(1X,' ENTRER NOPT QUI EST : ',/
     +       1X,'   -2 POUR UNE EQUIPOTENTIELLE',/
     +       1X,'   -1 POUR UN PLAN DE SYMETRIE',/
     +       1X,'   NT LE NBR DE TERMES (< 50) POUR R.L. GENERALE')
 1040 FORMAT(1X,'--> CAS ',I4,/,1X,' -- NOPT ? ')
 2050 FORMAT(1X,' RELATION LINEAIRE SOUS FORME GENERALE,',/
     +       1X,' ENTRER LES ',I3,' COUPLES (NUMERO DE NOEUD, DL)')
 1050 FORMAT(1X,'-- NUNOE,NUDL (TERME ',I3,') ?')
 3050 FORMAT(1X,I6,1X,I2,T40,'$ NUNOE NUDL (TERME ',I3,')')
 2060 FORMAT(1X,' DONNER LES COEFFICIENTS DE LA R.L.',/
     +       1X,'   COEF(1) = COEF(2)*U(DL(1))+..+COEF(N+1)*U(DL(N))',/
     +       1X,'   AVEC N LE NOMBRE DE TERME DE LA RELATION')
 1060 FORMAT(1X,'-- COEF(',I3,') ?')
 3060 FORMAT(1X,G15.7,T40,'$ COEF ( ',I3,')')
 3065 FORMAT(1X,2G15.7,T40,'$ COEF ( ',I3,')')
 2070 FORMAT(1X,' SAISIES POUR R.L. DE TYPE ''PLAN DE SYMETRIE'' ')
 2075 FORMAT(1X,' SAISIES POUR R.L. DE TYPE ''EQUIPOTENTIELLE'' ')
 2080 FORMAT(1X,' DONNER LE NOMBRE DE NUMEROS DE REFERENCE, ET ',
     +          'LEUR LISTE') 
 1080 FORMAT(1X,'-- NBREF ?')
 1090 FORMAT(1X,'-- NUREF(',I3,') ?')
 3090 FORMAT(1X,I4,T40,'$ NBREF')
 3095 FORMAT(1X,8(I3,1X),T40,'$ NUREF')
 2100 FORMAT(1X,' POUR UNE R.L. DE TYPE ''PLAN DE SYMETRIE'' IL FAUT',/
     +       1X,' ENTRER NDIM+1 (',I2,') COEFFICIENTS TELS QUE, POUR',/
     +       1X,' TOUT NOEUD DE LA SURFACE CONSIDEREE : ',/
     +       1X,'   COEF(1)=COEF(2)*UX+COEF(3)*UY+COEF(4)*UZ',/
     +     1X,' (PAR EXEMPLE POUR UN VRAI PLAN DE SYMETRIE DE NORMALE',/
     +     1X,' (NX,NY,NZ) ON DONNERA COEF(1)=0,COEF(2)=NX,COEF(3)=NY',/
     +     1X,' COEF(4)=NZ)',/)
 3100 FORMAT(1X,I3,T40,'$ NDIM+1 (NTERMRL PLAN DE SYM)')
 1100 FORMAT(1X,'-- COEF(',I2,') ?')
 3150 FORMAT(1X,G15.7,T40,'$ COEF(',I2,')')
 3155 FORMAT(1X,2(G15.7,1X),T40,'$ COEF(',I2,')')
 2200 FORMAT(1X,' POUR UNE R.L. DE TYPE ''EQUIPOTENTIELLE'' IL FAUT',/
     +       1X,' DONNER UN NUMERO D''INCONNUE ET SON MNEMONIQUE, POUR',
     +      /1X,' QUE CELLE-CI SOIT CONSTANTE (MAIS INCONNUE) SUR LA',/
     +       1X,' SURFACE CONSIDEREE',
     +     1X,' ON DONNE CI-DESSOUS DES INFORMATIONS SUR LES INCONNUES',
     +  /1X,' VARIATIONNELLES PRESENTES DANS LE PB',
     +  ' (ISSUES DE LA MAIL)'/)
 1010 FORMAT(1X,'%% INFO SUR LES INCONNUES VARIATIONNELLES DU PB :')
 1000 FORMAT(5X,'INCONNUE NUMERO ',I2,' : ',A)
 2210 FORMAT(5X,'POSSEDE ',I2,' DEGRES DE LIBERTES DE MNEMONIQUES:')
 2220 FORMAT(10X,'   DL NUMERO ',I2,'   MNEMO : ',A)
 1200 FORMAT(1X,'-- NUINC, MNEMO ? ')
 3200 FORMAT(1X,I3,5X,A4,T40,'$ NUINC  MNEMO')
      END
