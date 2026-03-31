% This matlab code plots the nodes and branches of the street network. 
% The nodes are indicated by red circles, and the node number is shown
% to the right of the circle using a red font.
%
% The lines along which the congestion color of a branch (between two nodes)
% is read out are shown in black, and the branch numbers are shown along
% the branches using a black font.  A black cross is shown if the congestion
% color of the branch is read out at a single point.   
%
% Markus Hilpert
% Columbia University
% February 9, 2022   

function Show_Network;


% Read the parameters of the street network   
ZeroSt='01/01/00 00:00';
Branches   = ...
readtable('BRANCH_LIST.txt',...
          'Format','%f%f%f%f%s%f%f','Delimiter',',','HeaderLines',0);
for idx=1:size(Branches,1)
  if string(Branches.DateTime2(idx))==''
    Branches.DateTime2(idx)={ZeroSt};
  end  
end
Branches.DateTime2=datenum(Branches.DateTime2(:),'mm/dd/yy HH:MM');
Branches=table2array(Branches);


Nodes = load('NODE_LIST.txt');
TwoWay=zeros(size(Branches,1),1);
for idx=1:size(Branches,1)
  N1=Branches(idx,1);
  N2=Branches(idx,2);
  N1_xy(1)=Nodes(N1,2);
  N1_xy(2)=Nodes(N1,3);
  N2_xy(1)=Nodes(N2,2);
  N2_xy(2)=Nodes(N2,3);
  if TwoWay(idx)==0
    for idy=1:size(Branches,1)
      if (Branches(idy,1)==N2) & (Branches(idy,2)==N1)
        TwoWay(idx)=1;
        TwoWay(idy)=2;
      end
    end
  end  
end

      

% read in and plot map without traffic layer
Blank =imread('SouthBronx_Map.png');
figure(1)
clf
imshow(Blank)
hold on
axis on


% plot the nodes
for idx=1:size(Nodes,1)
  x1=Nodes(idx,2);
  y1=Nodes(idx,3);
  if (x1~=999 | y1~=999)
    plot(x1,y1,'-or');
    text(x1+1,y1,num2str(Nodes(idx,1)),'Color','r');
  end
end


% plot the branches
for idx=1:size(Branches,1)
  N1(1)=Nodes(Branches(idx,1),2);
  N1(2)=Nodes(Branches(idx,1),3);
  N2(1)=Nodes(Branches(idx,2),2);
  N2(2)=Nodes(Branches(idx,2),3);
  if ~(TwoWay(idx)==0)
    % This coordinate transformation ensures that the labels of the
    % two branches defining a two-way streets are separated:   
    [N1,N2]=Shift_Branch(N1,N2,[Branches(idx,3),Branches(idx,4)]);
  end
  X=0.5*(N1(1)+N2(1));
  Y=0.5*(N1(2)+N2(2));
  Phi1 = atan( (N2(2)-N1(2)) / (N2(1)-N1(1)) );
  Phi= atan2( (N2(2)-N1(2)) , (N2(1)-N1(1)) );
  Phi1=Phi1*180/pi;
  text(X,Y,num2str(idx),'Rotation',-Phi1);
  if ~isnan( Branches(idx,6)) & ~isnan( Branches(idx,7))
    X1=Branches(idx,4);
    Y1=Branches(idx,3);
    X2=Branches(idx,7);
    Y2=Branches(idx,6);
    plot([Y1,Y2], [X1,X2], 'k-','LineWidth',0.1)
  else
    plot(Branches(idx,3),Branches(idx,4), 'kx','LineWidth',0.1)
  end
end


function [N1,N2] = Shift_Branch(N1,N2,P)
%-------------------------------------------------------------------
Sepa=3;
Phi1 = atan( (N2(2)-N1(2)) / (N2(1)-N1(1)) );
Phi= atan2( (N2(2)-N1(2)) , (N2(1)-N1(1)) );
dY=cos(Phi);
dX=-sin(Phi);
Side = ( P(1)-N1(1) ) * (N2(2)-N1(2)) - (P(2)-N1(2)) * (N2(1)-N1(1));
N1 = N1 - Sepa * [dX,dY] * sign(Side);
N2 = N2 - Sepa * [dX,dY] * sign(Side);  
