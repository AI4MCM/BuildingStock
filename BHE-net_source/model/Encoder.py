import torch
import torch.nn as nn
from torchsummary import summary
import torch.nn.functional as F

from model.SK_Attention import SKBlock as Attention_module
class Encoder_resnet_attention(nn.Module):  ###上下用融合模块
    def __init__(self, s1_channel=2, s2_channel=4):

        super(Encoder_resnet_attention, self).__init__()
        self.pre_sen1 = nn.Sequential(
            nn.Conv2d(s1_channel, 16, 3, 1, 1, bias=False),
            nn.BatchNorm2d(16),
            nn.ReLU()
        )
        self.pre_sen2 = nn.Sequential(
            nn.Conv2d(s2_channel, 16, 3, 1, 1, bias=False),
            nn.BatchNorm2d(16),
            nn.ReLU()
        )

        self.layer1_1 = self.make_layer(16, 32, 2, stride=2)
        self.layer2_1 = self.make_layer(16, 32, 2, stride=2)

        self.layer1_2 = self.make_layer(32, 64, 2, stride=2)
        self.layer2_2 = self.make_layer(32, 64, 2, stride=2)

        self.layer1_3 = self.make_layer(64, 128, 2, stride=2)
        self.layer2_3 = self.make_layer(64, 128, 2, stride=2)

        self.layer1_4 = self.make_layer(128, 256, 2, stride=2)
        self.layer2_4 = self.make_layer(128, 256, 2, stride=2)

        self.SELayer1_1=Attention_module(32) ##CBAMLayer
        self.SELayer2_1=Attention_module(32) ##CBAMLayer

        self.SELayer1_2=Attention_module(64) ##CBAMLayer
        self.SELayer2_2=Attention_module(64) ##CBAMLayer

        self.SELayer1_3=Attention_module(128) ##CBAMLayer
        self.SELayer2_3=Attention_module(128) ##CBAMLayer

        self.SELayer1_4=Attention_module(256) ##CBAMLayer
        self.SELayer2_4=Attention_module(256) ##CBAMLayer

        self.SELayer1_5=Attention_module(512) ##CBAMLayer
        self.SELayer2_5=Attention_module(512) ##CBAMLayer

        # self.conv1_5 = nn.Sequential(nn.Conv2d(512, 256, 3, 1, 1, bias=False), nn.BatchNorm2d(256), nn.ReLU())
        # self.conv2_5 = nn.Sequential(nn.Conv2d(512, 256, 3, 1, 1, bias=False), nn.BatchNorm2d(256), nn.ReLU())
        # self.conv1_4 = nn.Sequential(nn.Conv2d(256, 128, 3, 1, 1, bias=False), nn.BatchNorm2d(128), nn.ReLU())
        # self.conv2_4 = nn.Sequential(nn.Conv2d(256, 128, 3, 1, 1, bias=False), nn.BatchNorm2d(128), nn.ReLU())

    def make_layer(self, inchannel, outchannel, block_num, stride=1):
        shortcut = nn.Sequential(nn.Conv2d(inchannel, outchannel, 1, stride, bias=False), nn.BatchNorm2d(outchannel))
        layers = []
        layers.append(ResidualBlock(inchannel, outchannel, stride, shortcut))
        for i in range(1, block_num):
            layers.append(ResidualBlock(outchannel, outchannel))
        return nn.Sequential(*layers)

    def forward(self, sentinel1, sentinel2, mutul):

        x1_1 = self.pre_sen1(sentinel1)  ## 16*256*256
        x2_1 = self.pre_sen2(sentinel2)

        # new1=self.SELayer1_1(x1_1,x2_1)
        # new1_2=self.SELayer2_1(x1_1,x2_1)
        # x1_1= new1 + x1_1
        # x2_1 = new1_2 + x2_1

        x1_2 = self.layer1_1(x1_1)
        x2_2 = self.layer2_1(x2_1)

        # new2=self.SELayer1_2(x1_2,x2_2)
        # new2_2=self.SELayer2_2(x1_2,x2_2)
        # x1_2=new2 + x1_2
        # x2_2=new2_2 + x2_2

        x1_3 = self.layer1_2(x1_2)
        x2_3 = self.layer2_2(x2_2)

        # new3=self.SELayer1_3(x1_3,x2_3)
        # new3_2=self.SELayer2_3(x1_3,x2_3)
        # x1_3=new3 + x1_3
        # x2_3=new3_2 + x2_3

        x1_4 = self.layer1_3(x1_3)
        x2_4 = self.layer2_3(x2_3)

        if mutul:
            new4 = self.SELayer1_4(x1_4, x2_4)
            new4_2 = self.SELayer2_4(x1_4, x2_4)
            x1_4 = new4 + x1_4
            x2_4 = new4_2 + x2_4

        x1_5 = self.layer1_4(x1_4)
        x2_5 = self.layer2_4(x2_4)

        if mutul:
            new5 = self.SELayer1_5(x1_5, x2_5)
            new5_2 = self.SELayer2_5(x1_5, x2_5)
            x1_5 = new5 + x1_5
            x2_5 = new5_2 + x2_5

        return [x1_5, x2_5], [x1_4, x2_4], [x1_3, x2_3], [x1_2, x2_2], [x1_1, x2_1]


class Encoder_basic_plus_bySEnet(nn.Module):  ###编码部分将光学和SAR融合
    def __init__(self, in_channels, aux=True):
        self.aux = aux
        super(Encoder_basic_plus_bySEnet, self).__init__()
        self.sen1 = Encoder_ResNet(2)
        self.sen2 = Encoder_ResNet(4)

        self.conv1 = nn.Sequential(nn.Conv2d(in_channels, 16, 3, 1, 1,bias=False), nn.BatchNorm2d(16), nn.ReLU())
        self.conv1_2 = nn.Sequential(nn.Conv2d(16, 16, 3, 1, 1,bias=False), nn.BatchNorm2d(16), nn.ReLU() ) #CSPLayer(16,16) #
        
        self.maxpool1 = nn.MaxPool2d(kernel_size=2) #Focus(16, 16)#
        self.conv2 = nn.Sequential(nn.Conv2d(16, 32, 3, 1, 1,bias=False), nn.BatchNorm2d(32), nn.ReLU())
        self.conv2_2 =  nn.Sequential(nn.Conv2d(32, 32, 3, 1, 1,bias=False), nn.BatchNorm2d(32), nn.ReLU() )#CSPLayer(32, 32)#

        self.maxpool2 = nn.MaxPool2d(kernel_size=2) 
        self.conv3 = nn.Sequential(nn.Conv2d(32, 64, 3, 1, 1,bias=False), nn.BatchNorm2d(64), nn.ReLU())
        self.conv3_2 =  nn.Sequential(nn.Conv2d(64, 64, 3, 1, 1,bias=False), nn.BatchNorm2d(64), nn.ReLU() ) #CSPLayer(64, 64)#

        self.maxpool3 = nn.MaxPool2d(kernel_size=2)  #Focus(128, 128)#
        self.conv4 = nn.Sequential(nn.Conv2d(64, 128, 3, 1, 1,bias=False), nn.BatchNorm2d(128), nn.ReLU())
        self.conv4_2 = nn.Sequential(nn.Conv2d(128, 128, 3, 1, 1,bias=False), nn.BatchNorm2d(128), nn.ReLU() ) #CSPLayer(128, 128)# 
        
        self.maxpool4 = nn.MaxPool2d(kernel_size=2) #Focus(256,256)#
        self.conv5 = nn.Sequential(nn.Conv2d(128, 256, 3, 1, 1,bias=False), nn.BatchNorm2d(256), nn.ReLU())
        self.conv5_2 = nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1,bias=False), nn.BatchNorm2d(256), nn.ReLU()) #CSPLayer(256, 256)# 

        self.SELayer1_1=Attention_module(32) ##CBAMLayer
        self.SELayer1_2=Attention_module(64) ##CBAMLayer 
        self.SELayer1_3=Attention_module(128) ##CBAMLayer
        self.SELayer1_4=Attention_module(256) ##CBAMLayer
        self.SELayer1_5=Attention_module(512) ##CBAMLayer

    def forward(self, sentinel1, sentinel2):
        u1_5, u1_4,u1_3,u1_2,u1_1 = self.sen1(sentinel1) #256*16*16
        u2_5, u2_4,u2_3,u2_2,u2_1 =self.sen2(sentinel2)

        conv1=self.conv1(sentinel2) 
        conv1=self.conv1_2(conv1)  #16 256 256
        maxpool1 = self.maxpool1(self.SELayer1(conv1 , u1_1)) #e([16, 16, 256, 256]) torch.Size([16, 16, 256, 256])
        conv2=self.conv2(maxpool1)
        
        conv2=self.conv2_2(conv2)  # 32 128 128
        maxpool2 = self.maxpool2(self.SELayer2(conv2,u1_2))  # 32 128 128
        conv3=self.conv3(maxpool2)
        conv3=self.conv3_2(conv3)##64 64 64

        maxpool3 = self.maxpool3(self.SELayer3(conv3,u1_3))  #64
        conv4=self.conv4(maxpool3)  
        conv4=self.conv4_2(conv4)

        maxpool4 = self.maxpool4(self.SELayer4(conv4,u1_4))  #32
        conv5=self.conv5(maxpool4)
        conv5=self.conv5_2(conv5)

        conv5=self.SELayer5(u1_5 , conv5)
        return conv5, conv4, conv3, conv2, conv1

class Encoder_Unet(nn.Module):  ###基础的编码网络
    def __init__(self, in_channels=3):

        super(Encoder_Unet, self).__init__()

        self.conv1 = nn.Sequential(
            nn.Conv2d(in_channels, 16, 3, 1, 1, bias=False),
            nn.BatchNorm2d(16),
            nn.ReLU()
        )

        self.conv1_2 = nn.Sequential(
            nn.Conv2d(16, 16, 3, 1, 1, bias=False),
            nn.BatchNorm2d(16),
            nn.ReLU()
        )

        self.maxpool1 = nn.MaxPool2d(kernel_size=2) #Focus(16, 16)#

        self.conv2 = nn.Sequential(nn.Conv2d(16, 32, 3, 1, 1,bias=False), nn.BatchNorm2d(32), nn.ReLU())
        self.conv2_2 = nn.Sequential(nn.Conv2d(32, 32, 3, 1, 1,bias=False), nn.BatchNorm2d(32), nn.ReLU() )#CSPLayer(32, 32)#
        self.maxpool2 = nn.MaxPool2d(kernel_size=2)  #Focus(32, 32)#

        self.conv3 = nn.Sequential(nn.Conv2d(32, 64, 3, 1, 1,bias=False), nn.BatchNorm2d(64), nn.ReLU())
        self.conv3_2 = nn.Sequential(nn.Conv2d(64, 64, 3, 1, 1,bias=False), nn.BatchNorm2d(64), nn.ReLU() ) #CSPLayer(64, 64)#
        self.maxpool3 = nn.MaxPool2d(kernel_size=2)  #Focus(64, 64)#

        self.conv4 = nn.Sequential(nn.Conv2d(64, 128, 3, 1, 1,bias=False), nn.BatchNorm2d(128), nn.ReLU())
        self.conv4_2 =nn.Sequential(nn.Conv2d(128, 128, 3, 1, 1,bias=False), nn.BatchNorm2d(128), nn.ReLU() ) #CSPLayer(128, 128)# 
        self.maxpool4 = nn.MaxPool2d(kernel_size=2)  #Focus(128, 128)#

        self.center = nn.Sequential(nn.Conv2d(128, 256, 3, 1, 1,bias=False), nn.BatchNorm2d(256), nn.ReLU())
        self.center_2 = nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1,bias=False), nn.BatchNorm2d(256), nn.ReLU() ) #CSPLayer(256, 256)#
        self.maxpool5 = nn.MaxPool2d(kernel_size=2) #Focus(256, 256)#

    def forward(self, x):
        conv1=self.conv1(x)
        conv1=self.conv1_2(conv1)
        maxpool1 = self.maxpool1(conv1) 

        conv2=self.conv2(maxpool1)
        conv2=self.conv2_2(conv2)
        maxpool2 = self.maxpool2(conv2)  

        conv3=self.conv3(maxpool2)
        conv3=self.conv3_2(conv3)
        maxpool3 = self.maxpool3(conv3)  

        conv4=self.conv4(maxpool3)
        conv4=self.conv4_2(conv4)
        maxpool4 = self.maxpool4(conv4)  
        
        center=self.center(maxpool4)
        center=self.center_2(center)

        return center, conv4, conv3, conv2, conv1

    def frozen_feature(self):
        features = [self.conv1,self.conv1_2,self.conv2, self.conv2_2,self.cov3,self.conv3_2]
        for para in enumerate(features):
            para = para.parameters()
            para.requires_grad = False


class Encoder_ResNet(nn.Module):  
    def __init__(self, in_channels):
        super(Encoder_ResNet, self).__init__() 
        self.conv1 = nn.Sequential(
            nn.Conv2d(in_channels, 16, 3, 1, 1, bias=False),
            nn.BatchNorm2d(16),
            nn.ReLU()
        )

        self.layer1 = self.make_layer(16,32,4,stride=2)

        self.layer2 = self.make_layer(32,64,4,stride=2)

        self.layer3 = self.make_layer(64,128,4,stride=2)

        self.layer4 = self.make_layer(128,256,3,stride=2)

    def make_layer(self,inchannel,outchannel,block_num,stride=1):
        shortcut = nn.Sequential(nn.Conv2d(inchannel,outchannel,1,stride,bias=False),nn.BatchNorm2d(outchannel))
        layers = []
        layers.append(ResidualBlock(inchannel,outchannel,stride,shortcut)) 
        for i in range(1,block_num):
            layers.append(ResidualBlock(outchannel,outchannel))
        return nn.Sequential(*layers)

    def forward(self, x):
        x1 = self.conv1(x)

        x2 = self.layer1(x1) 

        x3 = self.layer2(x2) 

        x4 = self.layer3(x3) 

        x5 = self.layer4(x4) 

        return x5,x4,x3,x2,x1 

class ResidualBlock(nn.Module):
    def __init__(self,inchannel,outchannel,stride=1,shortcut=None): 
        super(ResidualBlock, self).__init__() 
        self.left = nn.Sequential(  
            nn.Conv2d(inchannel,outchannel,3,stride,1,bias=False),
            nn.BatchNorm2d(outchannel),
            nn.ReLU(inplace=True),
            nn.Conv2d(outchannel,outchannel,3,1,1,bias=False),
            nn.BatchNorm2d(outchannel))
        self.right = shortcut 
        
    def forward(self,x): # ResidualBlock的前向传播函数 （29）
        out = self.left(x) 
        if self.right is None: 
            residual = x 
        else: 
            residual = self.right(x)
        out += residual
        return F.relu(out)

class Encoder_basic_plus(nn.Module):  ###编码部分将光学和SAR融合
    def __init__(self, in_channels, aux=True):
        self.aux = aux
        super(Encoder_basic_plus, self).__init__()
        self.sen1 = Encoder_Unet(2)
        self.conv1 = nn.Sequential(nn.Conv2d(in_channels, 16, 3, 1, 1,bias=False), nn.BatchNorm2d(16), nn.ReLU())
        self.conv1_2 = nn.Sequential(nn.Conv2d(16, 16, 3, 1, 1,bias=False), nn.BatchNorm2d(16), nn.ReLU() )#CSPLayer(16,16) #
        
        self.maxpool1 = nn.MaxPool2d(kernel_size=2) #Focus(32, 32)#
        self.conv2 = nn.Sequential(nn.Conv2d(32, 32, 3, 1, 1,bias=False), nn.BatchNorm2d(32), nn.ReLU())
        self.conv2_2 = nn.Sequential(nn.Conv2d(32, 32, 3, 1, 1,bias=False), nn.BatchNorm2d(32), nn.ReLU() )# CSPLayer(32, 32)#
        
        self.maxpool2 = nn.MaxPool2d(kernel_size=2) #Focus(64, 64)#
        self.conv3 = nn.Sequential(nn.Conv2d(64, 64, 3, 1, 1,bias=False), nn.BatchNorm2d(64), nn.ReLU())
        self.conv3_2 =  nn.Sequential(nn.Conv2d(64, 64, 3, 1, 1,bias=False), nn.BatchNorm2d(64), nn.ReLU() )#CSPLayer(64, 64)#
        
        self.maxpool3 = nn.MaxPool2d(kernel_size=2)  #Focus(128, 128)#
        self.conv4 = nn.Sequential(nn.Conv2d(128, 128, 3, 1, 1,bias=False), nn.BatchNorm2d(128), nn.ReLU())
        self.conv4_2 = nn.Sequential(nn.Conv2d(128, 128, 3, 1, 1,bias=False), nn.BatchNorm2d(128), nn.ReLU() )#CSPLayer(128, 128)# 
        
        self.maxpool4 = nn.MaxPool2d(kernel_size=2) #Focus(256,256)#
        self.conv5 = nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1,bias=False), nn.BatchNorm2d(256), nn.ReLU())
        self.conv5_2 =  nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1,bias=False), nn.BatchNorm2d(256), nn.ReLU() )#CSPLayer(256, 256)#

    def forward(self, sentinel1, sentinel2):
        u1_5, u1_4,u1_3,u1_2,u1_1 = self.sen1(sentinel1) #256*16*16
        
        conv1=self.conv1(sentinel2) 
        conv1=self.conv1_2(conv1)  #16 256 256
        maxpool1 = self.maxpool1(torch.cat([conv1,u1_1],1)) #e([16, 16, 256, 256]) torch.Size([16, 16, 256, 256])
        conv2=self.conv2(maxpool1)
        conv2=self.conv2_2(conv2)  # 32 128 128

        maxpool2 = self.maxpool2(torch.cat([conv2,u1_2],1))  # 32 128 128
        conv3=self.conv3(maxpool2)
        conv3=self.conv3_2(conv3)##64 64 64

        maxpool3 = self.maxpool3(torch.cat([conv3,u1_3],1))  #64
        conv4=self.conv4(maxpool3)  
        conv4=self.conv4_2(conv4)

        maxpool4 = self.maxpool4(torch.cat([conv4,u1_4],1) )  #32
        conv5=self.conv5(maxpool4)
        conv5=self.conv5_2(conv5) #torch.Size([16, 256, 16, 16])

        return conv5,conv4, conv3, conv2, conv1

    def frozen_feature(self):
        features = [self.conv1,self.conv1_2,self.conv2, self.conv2_2,self.cov3,self.conv3_2]
        for para in enumerate(features):
            para = para.parameters()
            para.requires_grad = False



if __name__ == '__main__':

    device = 'cpu'
    source = torch.randn([16,2,256,256]).to(device)
    target = torch.randn([16,4,256,256]).to(device)
    net = Encoder_ResNet(in_channels=4).to(device)
    a1,a2,a3,a4,a5=net(target)
    print('ok')


