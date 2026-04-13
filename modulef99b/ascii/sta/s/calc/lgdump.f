      subroutine lgdump (code,lcode,option)
      integer lcode,code(lcode),inst,ix(2),lident,i,option
      character*256 ident
      character*10 kactio (100:149)
      real*8 xi
      equivalence (xi,ix)
c--------------------------------
      data kactio/
     +  'getexp'      ,  'moins'  , 'fsin'    , 'fcos'     , 'ftan'   ,
     +  'fatan'       , 'fexp'    , 'flog'    , 'flog10'   , 'fsqrt'  ,

     +  'fabs'        , 'fint'    , 'fnint'   , 'fasin'    , 'facos'  ,
     +  'fmax'        , 'fmin'    , 'fbool'   , 'fnot'     , 'readtp' ,

     +  'add'         , 'sous'    , 'mul'     , 'div'      , 'puis'   ,
     +  'fatan2'      , 'fsign'   , 'fmod'    , 'flt'      , 'fgt'    ,

     +  'gettp'       , '****'    , '****'    , '****'     , '****'   ,
     +  '****'        , '****'    , '****'    , '****'     , '****'   ,

     +   'pi'         , 'setexp'  , 'putmrk'  , 'putins'   , 'putun'  ,
     +   'putzero'    , 'dup'     , '****'    , '****'     , 'putfin' /
c---------------------------------------
      inst = 0
      print *,' ------------------------------------------- '
      print *,' dump du code genere '
      print *,' ------------------------------------------- '
      if(option.eq.2) then
        print *, lcode
        print '(5(i12,'',''))',(code(i),i=1,lcode)
        print *,' ------------------------------------------- '
      endif
1     continue
      inst = inst + 1
      if(inst.le.lcode) then
        print '(1x,i3,a,$)',inst,' : '
        goto (1000,1001,1002,1003,1004,1005,1006,1007,1008,1009
     +       ,1010                   )code(inst)-999
        if (code(inst).ge.100.and.code(inst).lt.150) then
          print *,'action ',code(inst),'                 -- '
     +           , kactio(code(inst))
        else
          print *,'action ',code(inst)
        endif
        goto 1
1000    continue
         print *,' goto ',code(inst+1)
         inst = inst + 1
         goto 1
1001    continue
         print*,'print exp'
         goto 1
1002    continue
         print*,'print string'
        goto 1
1003    continue
          print*,'fin print'
         goto 1
1004    continue
          inst = inst + 1
          print*,'puttype',code(inst)
        goto 1
1005    continue
           inst = inst + 1
           ix(1) = code(inst)
           inst = inst + 1
           ix(2) = code(inst)
           print *,'putnombre',xi
        goto 1
1006    continue
          inst  = inst + 1
          print *,' putvar ',code(inst)
        goto 1
1007    continue
c       putstring
        inst  = inst + 1
        lident = code(inst)
        do 10071 i=1,lident
          inst  = inst + 1
          ident(i:i)=char(code(inst))
10071   continue
        print *,'putstring ',ident(1:lident)
        goto 1
1008    continue
          print *,' setvar '
        goto 1
1009    continue
          print *,'getval'
        goto 1
1010    continue
c        if
         print *,'if'
        goto 1
      endif
      print *,' ------------------------------------------- '
      end         
