          SUBROUTINE IMMAI5(M,XM,IMPR)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT  : IMPRESSION DES TABLEAUX MAI5,MAI6,MAI7,MAI8
C  ---      MAI9,MAIA,MAIB,MAIC,MAID,MAIE,....MAIK DE LA SD MAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION M(*),XM(*)
      CHARACTER*4 MNEMOM
      COMMON/TRAVA1/NTITR(20),NDAT(2),NOMCRE(6),LONREE,IMPRE,IFILL(3)
      COMMON/ALMAIL/NEMAIL,
     + NMAI0,IAMAI0,LMAI0,NMAI1,IAMAI1,LMAI1,NMAI2,IAMAI2,LMAI2,
     + NMAI3,IAMAI3,LMAI3,NMAI4,IAMAI4,LMAI4,NMAI5,IAMAI5,LMAI5,
     + NMAI6,IAMAI6,LMAI6,NMAI7,IAMAI7,LMAI7,NMAI8,IAMAI8,LMAI8,
     + NMAI9,IAMAI9,LMAI9,NMAIA,IAMAIA,LMAIA,NMAIB,IAMAIB,LMAIB,
     + NMAIC,IAMAIC,LMAIC,NMAID,IAMAID,LMAID,NMAIE,IAMAIE,LMAIE,
     + NMAIF,IAMAIF,LMAIF,NMAIG,IAMAIG,LMAIG,NMAIH,IAMAIH,LMAIH,
     + NMAII,IAMAII,LMAII,NMAIJ,IAMAIJ,LMAIJ,NMAIK,IAMAIK,LMAIK,
     + NMAIL,IAMAIL,LMAIL
C
      IMPRIM = IINFO('I')
      IMPR1  = IABS(IMPR)
      NTYNOE = M(IAMAI2+4)
      NDIM   = M(IAMAI2)
      NTYELM = M(IAMAI2+2)
      NTYPOI = M(IAMAI2+5)
      NCACAR = M(IAMAI2+6)
      WRITE (IMPRIM,300)
      WRITE (IMPRIM,100) (I,M(IAMAI5-1+I),I=1,NTYNOE)
C
      K1=1
      KK=-1
      DO 3 I=1,NTYNOE
         K2=K1-1+M(IAMAI5-1+I)
         WRITE (IMPRIM,110) I
         N1=1
         DO 2 J=K1,K2
            NUI=M(IAMAI6-1+J)
            N=M(IAMAI7-1+J)
            N2=N1-1+N
            IA=4*NUI+IAMAI4-5
            DO 1 K=N1,N2
               KK=KK+1
               NM1=MNEMO(M(IAMAI8+KK),MNEMOM,0)
               WRITE (IMPRIM,120) (M(IA+KL),KL=1,4),NUI,NM1
    1       CONTINUE
            N1=N2+1
    2    CONTINUE
         K1=K2+1
    3 CONTINUE
C     ---  IMPRESSION DES TYPE DE POINTS   ---
      IF ( IMPR1 .GT. 2 ) THEN
         IF ( NCACAR .GT. 0 ) THEN
            WRITE (IMPRIM,310)
            IA=IAMAIA-1
            DO 5 I=1,NTYPOI
               N1=M(IAMAI9-1+I)
               WRITE (IMPRIM,130) I
               DO 4 N=1,N1
                  NM1=MNEMO(M(IA+N),MNEMOM,0)
                  WRITE (IMPRIM,140) NM1
    4          CONTINUE
               IA=IA+N1
    5       CONTINUE
         END IF
      END IF
C     ---   IMPRESSION DES TYPES D ELEMENTS   ---
      IF ( IMPR1 .LE. 2 ) RETURN
      WRITE (IMPRIM,320)
      IMM=(IAMAIJ)
      IMM1=(IAMAIK-1)/LONREE+1
      DO 9 J=1,NTYELM
         JJ=J-1
         ICTE1=M(IAMAIB+4*J-4)
         ICTE2=M(IAMAIB+4*J-3)
         ICTEL=M(IAMAIB+4*J-2)
         ICTE4=M(IAMAIB+4*J-1)
         ICMAIL=M(IAMAIC+JJ)
         INNOTE=M(IAMAID+JJ)
         INPTEL=M(IAMAIE+JJ)
         INTACE=M(IAMAIF+JJ)
         CALL TYPGEL(ICMAIL,NM1,NM2,NM3)
         WRITE (IMPRIM,200) J,ICTE1,ICTE2,ICTEL,ICTE4,NM1,NM2,NM3,
     +         INNOTE,INPTEL,INTACE
C
         IMM=IMM+1
         WRITE (IMPRIM,230)
         WRITE (IMPRIM,210)
         WRITE (IMPRIM,230)
         DO 6 JJ=1,INNOTE
            WRITE (IMPRIM,240) JJ,M(IMM),(XM(IMM1-1+K),K=1,NDIM)
            IMM1=IMM1+NDIM
            IMM=IMM+1
    6    CONTINUE
         WRITE (IMPRIM,230)
C        ---   TYPE DE POINTS   ---
         IMM=IMM+1
         WRITE (IMPRIM,230)
         WRITE (IMPRIM,220)
         WRITE (IMPRIM,230)
         DO 7 JJ=1,INPTEL
            WRITE (IMPRIM,202) JJ,M(IMM),(XM(IMM1-1+K),K=1,NDIM)
            IMM=IMM +1
            IMM1=IMM1+NDIM
    7    CONTINUE
         WRITE (IMPRIM,230)
C        ---    LISTE DES TABLEAUX ASSOCIES   ---
C        POINTAGE DU 1ER TABLEAU DU TYPE D'ELEMENT DANS MAII
         IF ( INTACE .LE. 0 ) GO TO 9
         DO 8 JJ=1,INTACE
            CALL TYPCLA(M(IMM),NM1,NM2)
            KK=M(IMM+1)
            IF(IMPR1.GE.3) WRITE (IMPRIM,250) JJ,NM1,NM2,KK,
     +                     (M(IMM+1+K),K=1,KK)
            KK=M(IMM+1)
            IMM=IMM+KK+2
    8    CONTINUE
    9 CONTINUE
C
C 100 FORMAT(' NUMBER OF VARIATIONAL UNKNOWNS FOR EACH NODE TYPE '/     #GB
C    +       1X,53('-')// ('  TYPE',I3,' :',I4))                        #GB
C 110 FORMAT(/' NODE TYPE       ',I3,' : '/1X,20('-'))                  #GB
C 120 FORMAT(10X,4A4,' (UNKNOWN  : ',I2,') : ',A4)                      #GB
C 130 FORMAT(/' POINT TYPE      ',I3,' : '/1X,20('-'))                  #GB
C 140 FORMAT(10X,A4)                                                    #GB
C 200 FORMAT( '  ELEMENT TYPE    ',I3,'     : '/2X,19('-')/             #GB
C    +        '  ELEMENT NAME                 : ',3A4,/                 #GB
C    +        '  ELEMENT CODE                 : ',I6/                   #GB
C    +        '  THE ELEMENT IS A             : ',3A4/                  #GB
C    +        '  NUMBER OF NODES              : ',I6/                   #GB
C    +        '  NUMBER OF POINTS             : ',I6/                   #GB
C    +        '  NUMBER OF ASSOCIATED TABLES  : ',I6)                   #GB
C 210 FORMAT(' | NODE  ','| TYPE  ','|    COORDINATES ON THE UNIT ',    #GB
C    +'ELEMENT                          |')                             #GB
C 240 FORMAT(1X,'|',I6,' |',I6,' | ',3G15.7,' |')                       #GB
C 220 FORMAT(' | POINT ','| TYPE  ','|    COORDINATES ON THE UNIT ',    #GB
C    +'ELEMENT                          |')                             #GB
C 202 FORMAT(1X,'|',I6,' |',I6,' | ',3G15.7,' |')                       #GB
C 230 FORMAT(1X,79('-'))                                                #GB
C 250 FORMAT('  TABLE   ',I6,' ( TYPE ',2A4,' ) : ',I3,                 #GB
C    +       '  MAX VALUE OF INDEX(ES) :',(10I6))                       #GB
C 300 FORMAT(/' TABLES   M A I 5   TO   M A I 8 '/1X,31('-')/           #GB
C    +    3X,'DESCRIPTION OF NODE TYPES'/)                              #GB
C 310 FORMAT(/' TABLES   M A I 9  AND  M A I A '/1X,30('-')/            #GB
C    +    3X,'DESCRIPTION OF POINT TYPES'/)                             #GB
C 320 FORMAT(/' TABLES    M A I B  TO   M A I K '/1X,31('-')/           #GB
C    +    3X,'DESCRIPTION OF ELEMENT TYPES'/)                           #GB
C
  100 FORMAT(' NOMBRE D''INCONNUES VARIATIONNELLES DE CHAQUE TYPE DE ', #F
     +'NOEUD'/1X,58('-')// ('  TYPE',I3,' :',I4))                       #F
  110 FORMAT(/' TYPE DE NOEUD   ',I3,' : '/1X,20('-'))                  #F
  120 FORMAT(10X,4A4,' (INCONNUE : ',I2,') : ',A4)                      #F
  130 FORMAT(/' TYPE DE POINT   ',I3,' : '/1X,20('-'))                  #F
  140 FORMAT(10X,A4)                                                    #F
  200 FORMAT( ' TYPE D''ELEMENT  ',I3,'     : '/2X,19('-')/             #F
     +        '  NOM DE L''ELEMENT            : ',3A4,/                 #F
     +        '  CODE DE L''ELEMENT           : ',I6/                   #F
     +        '  L''ELEMENT EST UN            : ',3A4/                  #F
     +        '  NOMBRE DE NOEUDS            : ',I6/                    #F
     +        '  NOMBRE DE POINTS            : ',I6/                    #F
     +        '  NOMBRE DE TABLEAUX ASSOCIES : ',I6)                    #F
  210 FORMAT(' | NOEUD ','| TYPE  ','|    COORDONNEES SUR L''ELEMENT UNI#F
     +TE                          |')                                   #F
  240 FORMAT(1X,'|',I6,' |',I6,' | ',3G15.7,' |')                       #F
  220 FORMAT(' | POINT ','| TYPE  ','|    COORDONNEES SUR L''ELEMENT UNI#F
     +TE                          |')                                   #F
  202 FORMAT(1X,'|',I6,' |',I6,' | ',3G15.7,' |')                       #F
  230 FORMAT(1X,79('-'))                                                #F
  250 FORMAT('  TABLEAU ',I6,' ( TYPE ',2A4,' ) : ',I3,                 #F
     +       '  INDICE(S) DE VALEUR MAXI :',(10I6))                     #F
  300 FORMAT(/' TABLEAUX  M A I 5   A   M A I 8 '/1X,31('-')/           #F
     +    3X,'DESCRIPTION DES TYPES DE NOEUDS'/)                        #F
  310 FORMAT(/' TABLEAUX  M A I 9  ET  M A I A '/1X,30('-')/            #F
     +    3X,'DESCRIPTION DES TYPES DE POINTS'/)                        #F
  320 FORMAT(/' TABLEAUX  M A I B   A   M A I K '/1X,31('-')/           #F
     +    3X,'DESCRIPTION DES TYPES D''ELEMENTS'/)                      #F
C
      END
