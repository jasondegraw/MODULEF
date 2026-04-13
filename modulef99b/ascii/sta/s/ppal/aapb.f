      PROGRAM AAPB
      PARAMETER (LM = 2000000)
C     ******  MULTICS SEULEMENT  ******
       CHARACTER*4 NOM
       COMMON /UNITES/IIN,IOUT,INT,IFUNI(29)
       COMMON M(LM)
       CALL ESPION('AAPB')
       INT=1
    1  CONTINUE
           PRINT *,' LECTURE DU NOM DU TABLEAU ET DE IMPRE ',
     +                                    '( < 0 <=> STOP )'
           READ *,NOM,IMPRE
           IF (IMPRE .LT. 0) STOP
           CALL PRTABL (M,NOM,IMPRE)
       GOTO 1
       END
