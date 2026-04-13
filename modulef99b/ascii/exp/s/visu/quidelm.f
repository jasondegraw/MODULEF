      subroutine quidelm(p0,nue,nuf,dym,coord,som,voi,typ,refs,refe,reff
     +   ,nbs,nbe,solut1,solut2,solut3,typag,nbcsol,nbsol)
      integer nue,nuf,dym,nbs,nbe,nbcsol(3),nbsol(3),typag(3)
      integer som(4,nbe),voi(4,nbe),typ(nbe)
      integer refs(nbs),refe(nbe),reff(2,nbe)
      real coord(dym,nbs),p0(dym)
      real solut1(1,*),solut2(dym,*),solut3(dym*dym,*)
      include 'td2d.ins'

      integer longg
      external longg
      
      integer i,j,k,l,nbso,lbuf,ibuf(4),refff(10),nbsom
      real p(3,4), ss(4), vv(3,4), tt(9,4)
      real s0,v0(3),t0(9)
      real matp(4,4), matp1(4,4), matv(3,3), matv1(3,3)
      double precision cb(3)
      character*256 buf
      integer nusf(3,4)  ! numero des 3 sommets d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/


2     format('       [',g14.7,',',g14.7,']')
3     format('       [',g14.7,',',g14.7,',',g14.7,']')
32    format('    ',i6,'  =[',g14.7,',',g14.7,']')
33    format('    ',i6,'  =[',g14.7,',',g14.7,',',g14.7,']')


      if(typ(nue).eq.segment)then
        buf='Type =Segment'
        nbsom=2
      elseif(typ(nue).eq.triangle)then
        buf='Type =Triangle'
        nbsom=3
        do l=1,nbsom    ! les 3 sommets
          do k=1,dym
c           sommets du triangle
            p(k,l)=coord(k,som(l,nue))
          enddo
        enddo
      elseif(typ(nue).eq.quadrangle)then
        buf='Type =Quadrangle'
        nbsom=4
        do l=1,nbsom    ! les 4 sommets
          do k=1,dym
c           sommets du quadrangle
            p(k,l)=coord(k,som(l,nue))
          enddo
        enddo
      elseif(typ(nue).eq.tetraedre)then
        buf='Type =Tetraedre'                                           #FR
c       buf='Type =Tetraedron'                                          #GB
        nbsom=4
        do l=1,nbsom    ! les 4 sommets
          do k=1,dym
c           sommets du tetraedre
            p(k,l)=coord(k,som(nusf(l,nuf),nue))
          enddo
        enddo
      else
        write(buf,'(a,i9)')'Type INCONNU:',typ(nue)                     #FR
c       write(buf,'(a,i9)')'UNKNOWN type:',typ(nue)                     #GB
        nbsom=0
      endif

      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

      write(buf,'(a,4i9)')
     +       'Numero des sommets:'                                      #FR
c    +       'Numero of the points:'                                    #GB
     +      ,(som(k,nue),k=1,nbsom)
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

      write(buf,'(a)')'Coordonnees des sommets:'                        #FR
c     write(buf,'(a)')'Coordinates of the points:'                      #GB
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)
      do l=1,nbsom
        if(dym.eq.2)then
          write(buf,32) som(k,nue),(p(k,l),k=1,dym)
        else
          write(buf,33) som(k,nue),(p(k,l),k=1,dym)
        endif
        call instxt(outfil,buf)
        lbuf=longg(buf)
        print*,'   ',buf(1:lbuf)           
      enddo

      write(buf,'(a,4i9)')
     +       'Numero des voisins:'                                      #FR
c    +       'Numero of the neighbours:'                                #GB
     +       ,(voi(k,nue),k=1,nbsom)
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

      do k=1,nbsom
        ibuf(k)=0
        if(som(k,nue).ne.0) ibuf(k)=refs(som(k,nue))  ! car som(k,nue) peut etre vide
      enddo
      write(buf,'(a,4i5)')
     +       'References des sommets:'                                  #FR
c    +       'Points references:'                                       #GB
     +       ,(ibuf(k),k=1,nbsom)
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

      write(buf,'(a,i5)')
     +      'Reference de l''element:'                                  #FR
c    +      'Element reference:'                                        #GB
     +      ,refe(nue)
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

      call dc_reff(reff(1,nue),refff)
      if(dym.eq.3)then
        write(buf,'(a,6i5)')
     +      'References des aretes:'                                    #FR
c    +      'Edges references:'                                         #GB
     +      ,(refff(k),k=1,6)
        call instxt(outfil,buf)
        lbuf=longg(buf)
        print*,buf(1:lbuf)
      endif
      write(buf,'(a,4i5)')
     +       'References des faces:'                                    #FR
c    +       'Faces references:'                                        #GB
     +       ,(refff(k),k=7,10)
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)

c     coordonnees barycentrique de P0
      if(dym.eq.3)then
        call rpr(p(1,1),p(1,2),p(1,3),matp,matp1,matv,matv1)
        call prmp3(matp,p(1,1),p(1,2),p(1,3))
        call prmp1(matp,p0)
      endif
      call cbary3(p(1,1),p(1,2),p(1,3),p0,cb)
      do nbso=1,3
        if(nbso.eq.1)then
          if(typag(nbso).eq.solu_som)then
            call instxt(outfil,' Solution scalaire aux sommets:')       #FR
c           call instxt(outfil,' Scalar Solution at points:')           #GB
            print*,' Solution scalaire aux sommets:'                    #FR
c           print*,' Scalar Solution at points:'                        #GB
            do k=1,nbsom
              write(buf,'(a,i9,a,g16.7)')'       ',som(k,nue),' ='
     +                                ,solut1(1,som(k,nue))
              call instxt(outfil,buf)
              lbuf=longg(buf)
              print*,'       ',buf(1:lbuf)
            enddo
            do l=1,nbsom
              ss(l)=solut1(1,som(nusf(l,nuf),nue))
            enddo
c           scalair en p0
            s0=ss(1)*cb(1)+ss(2)*cb(2)+ss(3)*cb(3)
            call instxt(outfil,
     +             ' Solution scalaire au point de designation:')       #FR
c    +             ' Scalar Solution at pick point:')                   #GB
            print*,' Solution scalaire au point de designation:'        #FR
c           print*,' Scalar Solution at pick point:'                    #GB
            write(buf,'(a,g16.7)')'         ',s0
            call instxt(outfil,buf)
            lbuf=longg(buf)
            print*,'        ',buf(1:lbuf)
          elseif(typag(nbso).eq.solu_elm)then
            call instxt(outfil,' Solution scalaire sur l''element:')    #FR
c           call instxt(outfil,' Scalar Solution on the element:')      #GB
            print*,' Solution scalaire sur l''element:'                 #FR
c           print*,' Scalar Solution on the element:'                   #GB
            write(buf,'(a,g16.7)') '         ',solut1(1,nue)
            call instxt(outfil,buf)
            lbuf=longg(buf)
            print*,'          ',buf(1:lbuf)
          endif
        elseif(nbso.eq.2)then
          if(typag(nbso).eq.solu_som)then
            call instxt(outfil,' Solution vectorielle aux sommets:')    #FR
c           call instxt(outfil,' Vectorial Solution at points:')        #GB
            print*,' Solution vectorielle aux sommets:'                 #FR
c           print*,' Vectorial Solution at points:'                     #GB
            do k=1,nbsom
              if(dym.eq.2)then
                write(buf,32)som(k,nue)
     +              ,(solut2(j,som(k,nue)),j=1,nbcsol(nbso))
              else
                write(buf,33)som(k,nue)
     +              ,(solut2(j,som(k,nue)),j=1,nbcsol(nbso))
              endif
              call instxt(outfil,buf)
              lbuf=longg(buf)
              print*,'    ',buf(1:lbuf)
            enddo
            do l=1,nbsom
              do k=1,nbcsol(nbso)
c               vitesse aux sommets
                vv(k,l)=solut2(k,som(nusf(l,nuf),nue))
              enddo
            enddo
c           vecteur en p0
            do k=1,dym
              v0(k)=vv(k,1)*cb(1)+vv(k,2)*cb(2)+vv(k,3)*cb(3)
            enddo
            call instxt(outfil,
     +             ' Solution vectorielle au point de designation:')    #FR
c    +             ' Vectorial Solution at pick point')                 #GB
            print*,' Solution vectorielle au point de designation:'     #FR
c           print*,' Vectorial Solution at pick point:'                 #GB
            if(dym.eq.2)then
              write(buf,2)(v0(k),k=1,dym)
            else
              write(buf,3)(v0(k),k=1,dym)
            endif
            call instxt(outfil,buf)
            lbuf=longg(buf)
            print*,'       ',buf(1:lbuf)
          elseif(typag(nbso).eq.solu_elm)then
            call instxt(outfil,' Solution vectorielle sur l''element:') #FR
c           call instxt(outfil,' Vectorial Solution on the element:')   #GB
            print*,' Solution vectorielle sur l''element:'              #FR
c           print*,' Vectorial Solution on the element:'                #GB
            if(dym.eq.2)then
              write(buf,2)(solut2(j,nue),j=1,nbcsol(nbso))
            else
              write(buf,3)(solut2(j,nue),j=1,nbcsol(nbso))
            endif
            call instxt(outfil,buf)
            lbuf=longg(buf)
            print*,'      ',buf(1:lbuf)
          endif
        elseif(nbso.eq.3)then
          if(typag(nbso).eq.solu_som)then
            do k=1,nbsom
              write(buf,'(a,i9)')
     +        ' Solution matricielle au sommet:',som(k,nue)             #FR
c    +        ' Matricial Solution at point:',som(k,nue)                #GB
              call instxt(outfil,buf)
              lbuf=longg(buf)
              print*,buf(1:lbuf)
              call prfmat(solut3(1,som(k,nue)),dym,outfil)
            enddo
            do l=1,nbsom
              do k=1,nbcsol(nbso)
c               matrice aux sommets
                tt(k,l)=solut3(k,som(nusf(l,nuf),nue))
              enddo
            enddo
c           tenseur en p0
            do k=1,dym*dym
              t0(k)=tt(k,1)*cb(1)+tt(k,2)*cb(2)+tt(k,3)*cb(3)
            enddo
            call instxt(outfil,
     +             ' Solution matricielle au point de designation:')    #FR
c    +             ' Matricial Solution at pick point:')                #GB
            print*,' Solution matricielle au point de designation:'     #FR
c           print*,' Matricial Solution at pick point:'                 #GB
            call prfmat(t0,dym,outfil)
          elseif(typag(nbso).eq.solu_elm)then
            write(buf,'(a,i9)')
     +          ' Solution matricielle sur l''element ',nue             #FR
c    +          ' Matricial Solution matricielle on the element ',nue   #GB
            call instxt(outfil,buf)
            lbuf=longg(buf)
            print*,buf(1:lbuf)
            call prfmat(solut3(1,nue),dym,outfil)
          endif
        endif
      enddo
      end
