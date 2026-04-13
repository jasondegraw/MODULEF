      SUBROUTINE CNVAPG(M,XM,NFDATA,DETAIL,NOMCLE,NDIM,ICONT,IBACK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  PREPARATION CONVERSATIONNELLE DES DONNEES DE APNOPO
C  ---    MOT CLE : 'TRAN' 'ROTA' 'SYMD' 'DILA' 'RECO' 'NUME'
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P-L GEORGE   INRIA 1985
C  ...................................................................
      CHARACTER*68 TEXTE,NOMCLE*4
      LOGICAL ITEST,ICONT,DETAIL
      DIMENSION M(*),XM(*)
C
C   DONNEES COMMUNES
C   ----------------
      IMPRIM = IINFO('IMPRIMANTE')
      IRECO = 0
      IF ( NOMCLE .NE. 'RECO' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1000)
      ELSE
         IF ( DETAIL ) WRITE (IMPRIM,1010)
      END IF
      WRITE (IMPRIM,3000)
      CALL LECTU3(1,IMPRE,NIVO1,NIVO2)
      IF ( NOMCLE .NE. 'RECO' ) THEN
         IBACK = IBACK + 1
         WRITE (NFDATA,3010) IMPRE,NIVO1,NIVO2
      END IF
C
C   CHANGEMENT DE NUMERO
C   --------------------
      IF ( NOMCLE .EQ. 'RECO' ) GO TO 7
    1 IF ( DETAIL ) WRITE (IMPRIM,1020)
      WRITE (IMPRIM,3020)
      CALL LECTU2(1,N2,N1)
      IBACK = IBACK + 1
      WRITE (NFDATA,3030) N2,N1
      IF ( N2 .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1040)
         DO 5 J1 = 1,N2
            WRITE (IMPRIM,3040)
            CALL LECTU2(1,NOLD,NNEW)
            IBACK = IBACK + 1
    5    WRITE (NFDATA,3050) NOLD,NNEW
      END IF
      IF ( N1 .NE. 0 ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1030)
         DO 3 J1 = 1,N1
            WRITE (IMPRIM,3060)
            CALL LECTU2(1,NOLD,NNEW)
            IBACK = IBACK + 1
    3    WRITE (NFDATA,3070) NOLD,NNEW
      END IF
    7 CONTINUE
      IF ( NOMCLE .EQ. 'NUME' ) RETURN
      IF ( IRECO .EQ. 1 ) RETURN
C
C   MODIFICATIONS GEOMETRIQUES
C   --------------------------
      IF ( NOMCLE .EQ. 'TRAN' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1050)
         WRITE (IMPRIM,3080)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         IBACK = IBACK + 1
         WRITE(NFDATA,3090)  XX,YY
      END IF
      IF ( NOMCLE .EQ. 'ROTA' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1060)
         WRITE (IMPRIM,4000)
         CALL LIBRSP(TETA)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         IBACK = IBACK + 1
         WRITE (NFDATA,4010) TETA,XX,YY
      END IF
      IF ( NOMCLE .EQ. 'SYMD' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1070)
         WRITE (IMPRIM,4020)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         CALL LIBRSP(ZZ)
         IBACK = IBACK + 1
         WRITE (NFDATA,4030) XX,YY,ZZ
      END IF
      IF ( NOMCLE .EQ. 'DILA' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1080)
         WRITE (IMPRIM,4040)
         CALL LIBRSP(DILX)
         CALL LIBRSP(DILY)
         CALL LIBRSP(XX)
         CALL LIBRSP(YY)
         IBACK = IBACK + 2
         WRITE(NFDATA,2080) DILX,DILY,XX,YY
      END IF
      IF ( NOMCLE .EQ. 'RECO' ) THEN
         IF ( DETAIL ) WRITE (IMPRIM,1090)
         WRITE (IMPRIM,4050)
         CALL LIBENT(NIVO3)
         CALL LIBRSP(EPS)
         CALL LIBENT(IOPT)
         IBACK = IBACK + 1
         WRITE (NFDATA,4060) IMPRE,NIVO1,NIVO2,NIVO3,EPS,IOPT
         IRECO = 1
         GO TO 1
      END IF
C
C1000 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL OF INITIAL MESH                       (I)  NIVEA1'/#GB
C    +       ' LEVEL OF RESULTING MESH                     (I)  NIVEA2')#GB
C1010 FORMAT(' PRINT PARAMETER                             (I)  IMPRE'/ #GB
C    +       ' LEVEL OF MESH ONE                           (I)  NIVEA1'/#GB
C    +       ' LEVEL OF MESH TWO                           (I)  NIVEA2')#GB
C1020 FORMAT(' NUMBER OF REFERENCE NUMBERS TO CHANGE       (I)  NBNNF ' #GB
C    +/      ' NNUMBER OF SUB-DOMAIN NUMBERS TO CHANGE     (I)  NBNNSD')#GB
C1030 FORMAT(' PER SUB-DOMAIN TO CHANGE : '/                            #GB
C    +       ' OLD SUB-DOMAIN NUMBER                  (I)  L' /         #GB
C    +       ' NEW NUMBER TO ASSIGN                   (I)  NNDSD(L)')   #GB
C1040 FORMAT(' PER REFERENCE TO CHANGE : '/                             #GB
C    +       ' OLD REFERENCE NUMBER                   (I)  L' /         #GB
C    +       ' NEW NUMBER TO ASSIGN                   (I)  NNF(L)')     #GB
C1050 FORMAT(' FIRST COMPONENT OF THE TRANSLATION     (R)  X'/          #GB
C    +       ' DSECOND COMPONENT                      (R)  Y')          #GB
C1060 FORMAT(' ROTATION ANGLE IN DEGREES              (R)  TETA '/      #GB
C    +       ' ABSCISSA OF THE ROTATION CENTRE        (R)  X'/          #GB
C    +       ' THE ORDONNATE                          (R)  Y')          #GB
C1070 FORMAT(' COEFFICIENTS OF THE STRAIGHT LINE AX+BY+C=0  (3R) ')     #GB
C1080 FORMAT(' COEFFICIENT OF EXPANSION W.R.T. X      (R)  DILX'/       #GB
C    +       '                          W.R.T. Y      (R)  DILY'/       #GB
C    +       ' ABSCISSA  OF AN INVARIANT POINT        (R)  XINV'/       #GB
C    +       ' ITS ORDONNATE                          (R)  YINV')       #GB
C2080 FORMAT(E15.7E2,2X,E15.7E2,T41,'$  DILX DILY'/                     #GB
C    +       E15.7E2,2X,E15.7E2,T41,'$  XINV YINV')                     #GB
C1090 FORMAT(' LEVEL OF THE RESULTING MESH            (I)  NIVEA3'/     #GB
C    +       ' PRECISION OF THE GLUING TOGETHER       (R)  EPS'/        #GB
C    +       ' OPTION FOR GLUING TOGETHER THE BOUNDARIES (I)  IOPT'/    #GB
C    +       '  **  0 : GLUING TOGETHER PURELY GEOMETRIC'/              #GB
C    +       '      1 : RESPECT THE REFERENCE NUMBERS OF POINTS')       #GB
C3000 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?' )                             #GB
C3010 FORMAT(3I6,T41,'$ IMPRE NIVEA1 NIVEA2 '  )                        #GB
C3020 FORMAT(' --  NBNNF NBNNSD ?')                                     #GB
C3030 FORMAT(2I6,T41,'$ NBNNF NBNNSD' )                                 #GB
C3040 FORMAT(' --  L NNF(L) ?' )                                        #GB
C3050 FORMAT(2I6,T41,'$ L NNF(L)' )                                     #GB
C3060 FORMAT(' --  L NNDSD(L) ?' )                                      #GB
C3070 FORMAT(2I6,T41,'$ L NNDSD(L)' )                                   #GB
C3080 FORMAT( ' --  X. Y. ?')                                           #GB
C3090 FORMAT(2E13.5E2,T41,'$  X. Y.' )                                  #GB
C4000 FORMAT(' --  TETA. X. Y. ?')                                      #GB
C4010 FORMAT(3E13.5E2,T41,'$ TETA. X. Y.')                              #GB
C4020 FORMAT(' --  A. B. C. ?')                                         #GB
C4030 FORMAT(3E13.5E2,T41,'$ A. B. C.')                                 #GB
C4040 FORMAT(' --  DILX DILY XINV YINV ?')                              #GB
C4050 FORMAT(' --  NIVEA3 EPS IOPT ?')                                  #GB
C4060 FORMAT(4I5,E13.5E2,I5,T41,'$ IMP NIV1 NIV2 NIV3 EPS IOPT')        #GB
C
 1000 FORMAT(' PARAMETRE D''IMPRESSION                      (I)  IMPRE'/#F
     +       ' NIVEAU DU MAILLAGE INITIAL                  (I)  NIVEA1'/#F
     +       ' NIVEAU DU MAILLAGE RESULTAT                 (I)  NIVEA2')#F
 1010 FORMAT(' PARAMETRE D''IMPRESSION                      (I)  IMPRE'/#F
     +       ' NIVEAU DU MAILLAGE UN                       (I)  NIVEA1'/#F
     +       ' NIVEAU DU MAILLAGE DEUX                     (I)  NIVEA2')#F
 1020 FORMAT(' NOMBRE DE NUMEROS DE REFERENCE A CHANGER    (I)  NBNNF ' #F
     +/      ' NOMBRE DE NUMEROS DE SOUS-DOMAINE A CHANGER (I)  NBNNSD')#F
 1030 FORMAT(' PAR SOUS-DOMAINE A CHANGER : '/                          #F
     +       ' ANCIEN NUMERO DE SOUS-DOMAINE          (I)  L' /         #F
     +       ' NOUVEAU NUMERO A AFFECTER              (I)  NNDSD(L)')   #F
 1040 FORMAT(' PAR REFERENCE A CHANGER : '/                             #F
     +       ' ANCIEN NUMERO DE REFERENCE             (I)  L' /         #F
     +       ' NOUVEAU NUMERO A AFFECTER              (I)  NNF(L)')     #F
 1050 FORMAT(' PREMIERE COMPOSANTE DE LA TRANSLATION  (R)  X'/          #F
     +       ' DEUXIEME COMPOSANTE                    (R)  Y')          #F
 1060 FORMAT(' ANGLE DE ROTATION EN DEGRES            (R)  TETA '/      #F
     +       ' ABSCISSE DU CENTRE DE ROTATION         (R)  X'/          #F
     +       ' SON ORDONNEE                           (R)  Y')          #F
 1070 FORMAT(' COEFFICIENTS DE LA DROITE DE SYMETRIE AX+BY+C=0  (3R) ') #F
 1080 FORMAT(' COEFFICIENT DE DILATATION SELON X      (R)  DILX'/       #F
     +       '                           SELON Y      (R)  DILY'/       #F
     +       ' ABSCISSE D''UN POINT INVARIANT          (R)  XINV'/      #F
     +       ' SON ORDONNEE                           (R)  YINV')       #F
 2080 FORMAT(E15.7E2,2X,E15.7E2,T41,'$  DILX DILY'/                     #F
     +       E15.7E2,2X,E15.7E2,T41,'$  XINV YINV')                     #F
 1090 FORMAT(' NIVEAU DU MAILLAGE RESULTAT            (I)  NIVEA3'/     #F
     +       ' PRECISION DU RECOLLEMENT               (R)  EPS'/        #F
     +       ' OPTION POUR RECOLLER LES FRONTIERES    (I)  IOPT'/       #F
     +       '  **  0 : RECOLLEMENT PUREMENT GEOMETRIQUE '/             #F
     +       '      1 : ON TIENT COMPTE DES NUMEROS DE REFERENCE')      #F
 3000 FORMAT(' --  IMPRE NIVEA1 NIVEA2 ?' )                             #F
 3010 FORMAT(3I6,T41,'$ IMPRE NIVEA1 NIVEA2 '  )                        #F
 3020 FORMAT(' --  NBNNF NBNNSD ?')                                     #F
 3030 FORMAT(2I6,T41,'$ NBNNF NBNNSD' )                                 #F
 3040 FORMAT(' --  L NNF(L) ?' )                                        #F
 3050 FORMAT(2I6,T41,'$ L NNF(L)' )                                     #F
 3060 FORMAT(' --  L NNDSD(L) ?' )                                      #F
 3070 FORMAT(2I6,T41,'$ L NNDSD(L)' )                                   #F
 3080 FORMAT( ' --  X. Y. ?')                                           #F
 3090 FORMAT(2E13.5E2,T41,'$  X. Y.' )                                  #F
 4000 FORMAT(' --  TETA. X. Y. ?')                                      #F
 4010 FORMAT(3E13.5E2,T41,'$ TETA. X. Y.')                              #F
 4020 FORMAT(' --  A. B. C. ?')                                         #F
 4030 FORMAT(3E13.5E2,T41,'$ A. B. C.')                                 #F
 4040 FORMAT(' --  DILX DILY XINV YINV ?')                              #F
 4050 FORMAT(' --  NIVEA3 EPS IOPT ?')                                  #F
 4060 FORMAT(4I5,E13.5E2,I5,T41,'$ IMP NIV1 NIV2 NIV3 EPS IOPT')        #F
C
      END
