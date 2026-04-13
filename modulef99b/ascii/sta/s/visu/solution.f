      subroutine solution(ordre,cofsol,echsol)
      integer ordre,echsol
      real cofsol
      include 'td2d.ins'
      include 'bds.ins'
      external pticod
      integer pticod
      external get_obj,find_obj,creer_obj
      integer get_obj,find_obj,creer_obj
c ======================================================================
      integer i,j,ii,pto,dim,typag
      integer long,pto1,adr1,status
      character*64 nomfic
      character*4 typob,typtop,typsol

      if(fmark.le.0)then
        call instxt(outfil,
     +   'SOLUTION:ERREUR: PAS DE FENETRE MARQUEE: ABANDON')            #FR
c    +   'SOLUTION:ERROR: NO MARKED WINDOW. WE LEAVE')                  #GB
        call afftxt(outfil)
        call dring
        return
      endif
c      print*,'SOLUTION',ordre
      adr1=0
      if(ordre.eq.0)then ! appel au menu et verifications
c     ==================
        crtopo=0 ! pointeur sur objet topologie
        do i=1,mxsktx
          crsolu(i)=0  ! pointeur sur des solutions 
        enddo
        crnbso=0  ! nombre de solutions utilisee
        do i=1,pstktx
          read(stktxt(i)(1:1),'(i1)',err=789)dim
          if(stktxt(i)(3:6).eq.'topo')then
            typag=topologie
          elseif(stktxt(i)(3:6).eq.'ssom')then
            typag=solu_som
          elseif(stktxt(i)(3:6).eq.'selm')then
            typag=solu_elm
          endif
          long=lstktx(i)-12
          nomfic=stktxt(i)(13:lstktx(i))
          typob=stktxt(i)(8:11)
c          print*,'------------------------------------'
c          print*,'     lstktx(',i,')=',lstktx(i)
c          print*,'     "',stktxt(i)(1:lstktx(i)),'"'
c          print*,'     type= "',typob,'"'
c          print*,'     nom=  "',nomfic(1:long),'"'
          j=0
          do ii=1,long  ! suprime les blancs dans le nom 
            if(j.ne.0)nomfic(ii-j:i-j)=nomfic(ii:ii)
            if(nomfic(ii:ii).eq.' ')then
              j=j+1
            endif
          enddo
          long=long-j
          pto=find_obj(nomfic(1:long),typob,typag,dim)
          if(pto.gt.0)then
            call instxt(outfil,
     +      'L''objet "'//nomfic(1:long)//'" est deja present.')        #FR
c    +      'Object "'//nomfic(1:long)//'" is still present.')          #GB
            call instxt(outfil,'Avec comme type: "'//typob//'"')        #FR
c           call instxt(outfil,'With type: "'//typob//'"')              #GB
c            print*,'typage=',typage(pto)
            if(typage(pto).eq.topologie)then
              if(crtopo.le.0)then
                crtopo=pto ! memorise l'adresse de la topologie 
                typtop=typob
              else
                call instxt(outfil,
     +         'SOLUTION:ERREUR: il y a deja une topologie de definie') #FR
c    +         'SOLUTION:ERROR: there is still a defined topology')     #GB
                call instxt(outfil,'On ne n''utilisera pas celle ci')   #FR
c               call instxt(outfil,'We shall not use this one')         #GB
              endif
            else
              crnbso=crnbso+1
              crsolu(crnbso)=pto  ! memorise l'adresse de la solution 
              typsol=typob
            endif
          else
            call instxt(outfil,
     +      'L''objet "'//nomfic(1:long)//'" N''existe pas!.')          #FR
c    +      'Object "'//nomfic(1:long)//'" Does not existe!.')          #GB
            call dring
          endif
789       continue
        enddo
        pstktx=0
        if(crtopo.gt.0.and.crsolu(1).gt.0)then
          if( dimobj(crtopo).eq.2.and.nbcobj(crsolu(1)).eq.1    ! scalaire en 2d
     +    .or.dimobj(crtopo).eq.3.and.dimobj(crsolu(1)).eq.3    ! vectorielle en 3d
     +    )then  ! solution scalaire 
            if(nbsobj(crsolu(1)).ne.nbsobj(crtopo)
     +      .and.nbeobj(crsolu(1)).ne.nbsobj(crtopo)
     +      )then
              call instxt(outfil,
     +        'La taille de la solution ne convient pas a la topologie')#FR
c    +        'La taille de la solution ne convient pas a la topologie')#GB
              call afftxt(outfil)
            else
              call bactiv(pticod(surf_solut),.true.)
            endif
            return
          else
            call instxt(outfil,'Pour generer la surface il faut:')      #FR
c           call instxt(outfil,'To generate the surface we need:')      #GB
            call instxt(outfil,'---> une topo en 2D et une solution'    #FR
c           call instxt(outfil,'---> a topology  2D and a solution'     #GB
     +                // ' scalaire ')                                  #FR
c    +                // ' scalar ')                                    #GB
            call instxt(outfil,'---> une topo en 3D et une solution'    #FR
c           call instxt(outfil,'---> a topology  3D and a solution'     #GB
     +                // ' vectorielle')                                #FR
c    +                // ' vectorial')                                  #GB
          endif
        endif
        call bactiv(pticod(surf_solut),.false.)
        call afftxt(outfil)
      elseif(ordre.eq.1)then    ! creer solution  des hloc des sommets
c     ======================
        if(crtopo.le.0)then
          call instxt(outfil,
     +   'SOLUTION:HLOC:ERREUR: Il n''y a pas de topologie de definie') #FR
c    +   'SOLUTION:HLOC:ERROR: There is not a defined topology')        #GB
           call afftxt(outfil)
          return
        endif
c       creation de "SOLH" ; solution ( h-loc au sommets)
        pto1=creer_obj(namobj(crtopo)(1:lnamobj(crtopo))//'.solh'
     +                        ,'scal',solu_som,1)
        if(pto1.le.0)then
          call instxt(outfil,'SOLUTION:HLOC:ERREUR: Abandon')           #FR
c         call instxt(outfil,'SOLUTION:HLOC:ERROR: We leave')           #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        if(tracet.ne.0)then
          write(tracet,'(a,f8.5,a,i4,a,i1,a)')' make hloc coef',cofsol
     +         ,' scale',echsol,' with D',dimobj(crtopo)
     +         ,'  '//typtop//' '''//
     +          namobj(crtopo)(1:lnamobj(crtopo))//''''
        endif
        nbcobj(pto1)=1  ! nombre de champs de la solution
        nbsobj(pto1)=nbsobj(crtopo)    ! solution sur les sommets 
        nbeobj(pto1)=0
        call aldyalc(m,nbsobj(pto1),adsol(pto1),'solution adsol h')      ! solution 
          if(adsol(pto1).le.0)goto 20000
        call aldyalc(m,nbsobj(pto1),adr1,'solution adr1 h')      ! tableau de travail 1 
          if(adr1.le.0)goto 20000
        call gen_h(pto1,dimobj(crtopo),nbsobj(crtopo),nbeobj(crtopo)
     +   ,m(adcoor(crtopo)),m(adsom(crtopo)),m(adtyp(crtopo))
     +   ,m(adsol(pto1)),m(adr1))
        call aldydl(m,adr1)
      elseif(ordre.eq.2)then     ! creer solution  des qualites des elements
c     ======================
        if(crtopo.le.0)then
          call instxt(outfil,
     +'SOLUTION:QUAL_ELM:ERREUR: Il n''y a pas de topologie de definie')#FR
c    +'SOLUTION:QUAL_ELM:ERROR: There is not a defined topology')       #GB
           call afftxt(outfil)
           return
        endif
c       creation de "SOLE" ; solution ( qualite des elements)
        pto1=creer_obj(namobj(crtopo)(1:lnamobj(crtopo))//'.solq'
     +                           ,'scal',solu_elm,1)
        if(pto1.le.0)then
          call instxt(outfil,'SOLUTION:QUAL_ELM:ERREUR: Abandon')       #FR
c         call instxt(outfil,'SOLUTION:QUAL_ELM:ERROR: We leave')       #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        if(tracet.ne.0)then
          write(tracet,'(a,f8.5,a,i4,a,i1,a)')' make qual coef',cofsol
     +   ,' scale',echsol,' with D',dimobj(crtopo),'  '//typtop//' '''//
     +       namobj(crtopo)(1:lnamobj(crtopo))//''''
        endif
        nbcobj(pto1)=1  ! nombre de champs de la solution
        nbsobj(pto1)=0
        nbeobj(pto1)=nbeobj(crtopo)    ! solution aux elements 
        call aldyalc(m,nbeobj(pto1),adsol(pto1),'solution adsol qual')      ! solution 
          if(adsol(pto1).le.0)goto 20000
        call gen_q(pto1,dimobj(crtopo),nbsobj(crtopo),nbeobj(crtopo)
     +   ,m(adcoor(crtopo)),m(adsom(crtopo)),m(adtyp(crtopo))
     +   ,m(adsol(pto1)) )
      elseif(ordre.eq.3)then      ! creer solution  surface 
c     ======================
        if(crtopo.le.0.or.crsolu(1).le.0)then
          if(.not.(
     +         dimobj(crtopo).eq.2.and.dimobj(crsolu(1)).eq.1
     +     .or.dimobj(crtopo).eq.3.and.dimobj(crsolu(1)).eq.3)
     +    )then
            call instxt(outfil,
     +     'SOLUTION:SURF:ERREUR: Il faut une topologie 2D'             #FR
c    +     'SOLUTION:SURF:ERROR: we need a 2D topology'                 #GB
     +                  //' et une solution scalaire')                  #FR
c    +                  //' and a scalar solution')                     #GB
            call instxt(outfil,
     +     'ou une topologie 3D et une solution vectorielle')           #FR
c    +     'or a  3D topology and a vectorial solution')                #GB
            call afftxt(outfil)
            return
          endif
        endif
c       creation d'un objet 3D = surface solution sur l'objet 2D ou 3D
c       creation de la topologie
        pto1=creer_obj(namobj(crtopo)(1:lnamobj(crtopo))//'.surf'
     +                            ,typobj(crtopo),typage(crtopo),3)
        if(pto1.le.0)then
          call instxt(outfil,'SOLUTION:SURF:ERREUR: Abandon')           #FR
c         call instxt(outfil,'SOLUTION:SURF:ERROR: We leave')           #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        if(tracet.ne.0)then
          write(tracet,'(a,f8.5,a,i4,a,i1,a,i1,a)')
     +        ' make surf coef',cofsol,' scale',echsol,
     +        ' with D',dimobj(crtopo),'  '//typtop//' '''//
     +          namobj(crtopo)(1:lnamobj(crtopo))//''' , D'
     +         ,dimobj(crsolu(1)),'  '//typsol//' '''//
     +          namobj(crsolu(1))(1:lnamobj(crsolu(1)))//''''
        endif
        nbsobj(pto1)=nbsobj(crtopo)
        nbeobj(pto1)=nbeobj(crtopo) 
        call alloc_obj(pto1,status)
          if(status.ne.0)goto 20000
        call aldyalc(m,nbsobj(pto1),adr1,'solution adr1 surf')      ! tableau de travail 1 
          if(adr1.le.0)goto 20000 ! solution 
        call gen_s(nbsobj(crtopo),nbeobj(crtopo),pto1,crtopo,crsolu(1)
     +  ,m(adtyp(pto1)),m(adsom(pto1)),m(advoi(pto1)),m(adflg(pto1))
     +  ,m(adorig(pto1)),m(adnume(pto1)),m(adrefe(pto1))
     +  ,m(adreff(pto1)),m(adcoor(pto1)),m(adrefs(pto1)),m(adnum(pto1))
     +  ,m(adtyp(crtopo)),m(adsom(crtopo)),m(advoi(crtopo))
     +  ,m(adflg(crtopo))
     +  ,m(adorig(crtopo)),m(adnume(crtopo))
     +  ,m(adrefe(crtopo))
     +  ,m(adreff(crtopo)),m(adcoor(crtopo)),m(adrefs(crtopo))
     +  ,m(adnum(crtopo))
     +  ,m(adsol(crsolu(1))),max(nbsobj(crsolu(1)),nbeobj(crsolu(1)))
     +  ,m(adr1),dimobj(crtopo),nbcobj(crsolu(1)) ,cofsol,echsol
     +  )
        call aldydl(m,adr1)
      elseif(ordre.eq.4)then       ! creer solution  tresca
c     ======================
        if(crsolu(1).le.0)then
          if(.not.(dimobj(crsolu(1)).eq.4
     +            .or.dimobj(crsolu(1)).eq.9)
     +    )then
           call instxt(outfil,
     +     'SOLUTION:TRESCA:ERREUR:Il faut une solution tensorielle')   #FR
c    +     'SOLUTION:TRESCA:ERROR:We need a tensorial solution')        #GB
           call afftxt(outfil)
           return
          endif
        endif
c       creation d'une solution scalaire a partire d'une solution tensorielle
        call instxt(outfil,'TRESCA NON IMPLEMENTE')                     #FR
c       call instxt(outfil,'TRESCA UNIMPLEMENTED')                      #GB
        call afftxt(outfil)
      elseif(ordre.eq.5)then       ! creer solution  ref sommets
c     ======================
        if(crtopo.le.0)then
          call instxt(outfil,
     + 'SOLUTION:REF_SOM:ERREUR: Il n''y a pas de topologie de definie')#FR
c    + 'SOLUTION:REF_SOM:ERROR: There is not a defined topology')       #GB
           call afftxt(outfil)
          return
        endif
c       creation de "SOLR" ; solution ( ref au sommets)
        pto1=creer_obj(namobj(crtopo)(1:lnamobj(crtopo))//'.solr'
     +                        ,'scal',solu_som,1)
        if(pto1.le.0)then
          call instxt(outfil,'SOLUTION:REF_SOM:ERREUR: Abandon')        #FR
c         call instxt(outfil,'SOLUTION:REF_SOM:ERROR: We leave')        #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        if(tracet.ne.0)then
          write(tracet,'(a,f8.5,a,i4,a,i1,a)')' make refs coef',cofsol
     +   ,' scale',echsol,' with D',dimobj(crtopo),'  '//typtop//' '''//
     +          namobj(crtopo)(1:lnamobj(crtopo))//''''
        endif
        nbcobj(pto1)=1  ! nombre de champs de la solution
        nbsobj(pto1)=nbsobj(crtopo)    ! solution sur les sommets 
        nbeobj(pto1)=0
        call aldyalc(m,nbsobj(pto1),adsol(pto1)
     +                       ,'solution adsol sol_ref_som')      ! solution 
          if(adsol(pto1).le.0)goto 20000
        call gen_ref(0,pto1,dimobj(crtopo),nbsobj(crtopo),nbeobj(crtopo)
     +   ,m(adrefs(crtopo)),m(adrefe(crtopo)),m(adsol(pto1)))
      elseif(ordre.eq.6)then       ! creer solution  ref elements
c     ======================
        if(crtopo.le.0)then
          call instxt(outfil,
     + 'SOLUTION:REF_ELM:ERREUR: Il n''y a pas de topologie de definie')#FR
c    + 'SOLUTION:REF_ELM:ERROR: There is not a defined topology')       #GB
           call afftxt(outfil)
           return
        endif
c       creation de "SOLE" ; solution ( ref des elements)
        pto1=creer_obj(namobj(crtopo)(1:lnamobj(crtopo))//'.sole'
     +                           ,'scal',solu_elm,1)
        if(pto1.le.0)then
          call instxt(outfil,'SOLUTION:REF_ELM:ERREUR: Abandon')        #FR
c         call instxt(outfil,'SOLUTION:REF_ELM:ERROR: We leave')        #GB
          call afftxt(outfil)
          call dring
          return  ! si plus de place 
        endif
        if(tracet.ne.0)then
          write(tracet,'(a,f8.5,a,i4,a,i1,a)')' make refe coef',cofsol
     +   ,' scale',echsol,' with D',dimobj(crtopo),'  '//typtop//' '''//
     +          namobj(crtopo)(1:lnamobj(crtopo))//''''
        endif
        nbcobj(pto1)=1  ! nombre de champs de la solution
        nbsobj(pto1)=0
        nbeobj(pto1)=nbeobj(crtopo)    ! solution aux elements 
        call aldyalc(m,nbeobj(pto1),adsol(pto1)
     +                   ,'solution adsol sol_ref_elm')      ! solution 
          if(adsol(pto1).le.0)goto 20000
        call gen_ref(1,pto1,dimobj(crtopo),nbsobj(crtopo),nbeobj(crtopo)
     +   ,m(adrefs(crtopo)),m(adrefe(crtopo)),m(adsol(pto1)))
      endif
      return

20000 continue
      call instxt(outfil,'SOLUTION A DETECTE UNE ERREUR D''ALLOCATION:')#FR
c     call instxt(outfil,'SOLUTION DETECT A ALLOCATOR ERROR:')          #GB
      call instxt(outfil,'ON DESALOUE')                                 #FR
c     call instxt(outfil,'WE DEALLOCATE')                               #GB
      call afftxt(outfil)
      call dring
      if(adsol(pto1).gt.0)call aldydl(m,adsol(pto1)) ! solution 
      if(adr1.gt.0)call aldydl(m,adr1)
      end
