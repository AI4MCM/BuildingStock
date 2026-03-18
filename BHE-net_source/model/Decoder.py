import torch
import torch.nn as nn
from torchsummary import summary


class Decoder_basic(nn.Module):  ##带有跳跃连接的普通Unet解码网络 
    def __init__(self, num_classes=1):

        super(Decoder_basic, self).__init__()

        self.relu = nn.ReLU()
        self.up1 = nn.ConvTranspose2d(256, 256, kernel_size=2, stride=2)
        self.up2 = nn.ConvTranspose2d(128, 128, kernel_size=2, stride=2)
        self.up3 = nn.ConvTranspose2d(64, 64, kernel_size=2, stride=2)
        self.up4 = nn.ConvTranspose2d(32, 32, kernel_size=2, stride=2)

        self.convp1 = nn.Sequential(nn.Conv2d(384, 128, 3, 1, 1 ), nn.ReLU())
        self.convp1_2 = nn.Sequential(nn.Conv2d(128, 128, 3, 1, 1), nn.ReLU())# CSPLayer_decoder(128, 128) # 

        self.convp2 = nn.Sequential(nn.Conv2d(192, 64, 3, 1, 1), nn.ReLU())
        self.convp2_2 =  nn.Sequential(nn.Conv2d(64, 64, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(64, 64) # 

        self.convp3 = nn.Sequential(nn.Conv2d(96, 32, 3, 1, 1), nn.ReLU())
        self.convp3_2 =  nn.Sequential(nn.Conv2d(32, 32, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(32, 32) #
        
        self.convp4 =nn.Sequential(nn.Conv2d(48, 16, 3, 1, 1), nn.ReLU())
        self.convp4_2 =  nn.Sequential(nn.Conv2d(16, 16, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(16, 16) #

        self.final1=nn.Sequential(nn.Conv2d(16, num_classes, 1), nn.ReLU())

    def forward(self, encoder_c):
        x1, u1_4,u1_3,u1_2,u1_1 = encoder_c

        up1=self.up1(x1)
        final1=self.convp1(torch.cat([up1,u1_4],1) )
        final1=self.convp1_2(final1)

        up2=self.up2(final1)
        final2=self.convp2(torch.cat([up2,u1_3],1) )
        final2=self.convp2_2(final2)

        up3=self.up3(final2)
        final3=self.convp3(torch.cat([up3, u1_2],1) )
        final3=self.convp3_2(final3)

        up4=self.up4(final3)
        final4=self.convp4(torch.cat([up4,u1_1],1) )
        final4=self.convp4_2(final4)

        result1 = self.final1(final4)
        return result1 



class Decoder_basic_attention(nn.Module):  ##带有跳跃连接的普通Unet解码网络 
    def __init__(self, aux=True):
        self.aux = aux
        super(Decoder_basic_attention, self).__init__()

        self.relu = nn.ReLU()
        self.up0 = nn.ConvTranspose2d(512, 512, kernel_size=2, stride=2)
        self.up1 = nn.ConvTranspose2d(256, 256, kernel_size=2, stride=2)
        self.up2 = nn.ConvTranspose2d(128, 128, kernel_size=2, stride=2)
        self.up3 = nn.ConvTranspose2d(64, 64, kernel_size=2, stride=2)
        self.up4 = nn.ConvTranspose2d(32, 32, kernel_size=2, stride=2)

        self.convp0 = nn.Sequential(nn.Conv2d(768, 256, 3, 1, 1 ), nn.ReLU())
        self.convp0_2 =  nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(256, 256) #

        self.convp1 = nn.Sequential(nn.Conv2d(384, 128, 3, 1, 1 ), nn.ReLU())
        self.convp1_2 = nn.Sequential(nn.Conv2d(128, 128, 3, 1, 1), nn.ReLU())# CSPLayer_decoder(128, 128) # 

        self.convp2 = nn.Sequential(nn.Conv2d(192, 64, 3, 1, 1), nn.ReLU())
        self.convp2_2 =  nn.Sequential(nn.Conv2d(64, 64, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(64, 64) # 

        self.convp3 = nn.Sequential(nn.Conv2d(96, 32, 3, 1, 1), nn.ReLU())
        self.convp3_2 =  nn.Sequential(nn.Conv2d(32, 32, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(32, 32) #
        
        self.convp4 =nn.Sequential(nn.Conv2d(48, 16, 3, 1, 1), nn.ReLU())
        self.convp4_2 =  nn.Sequential(nn.Conv2d(16, 16, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(16, 16) #

        self.final1=nn.Conv2d(16, 1, 1)

    def forward(self, encoder_c):
        x1, u1_4,u1_3,u1_2,u1_1 = encoder_c

        up1=self.up1(x1)
        final1=self.convp1(torch.cat([up1,u1_4],1) )
        final1=self.convp1_2(final1)
        up2=self.up2(final1)

        final2=self.convp2(torch.cat([up2,u1_3],1) )
        final2=self.convp2_2(final2)

        up3=self.up3(final2)
        final3=self.convp3(torch.cat([up3, u1_2],1) )
        final3=self.convp3_2(final3)

        up4=self.up4(final3)
        final4=self.convp4(torch.cat([up4,u1_1],1) )
        final4=self.convp4_2(final4)

        result1 = self.final1(final4)
        return result1 



class Decoder_seg(nn.Module):  ##带有跳跃连接的普通Unet解码网络 
    def __init__(self, aux=True):
        self.aux = aux
        super(Decoder_seg, self).__init__()

        self.relu = nn.ReLU()
        self.up0 = nn.ConvTranspose2d(512*2, 512*2, kernel_size=2, stride=2)
        self.up1 = nn.ConvTranspose2d(256*2, 256*2, kernel_size=2, stride=2)
        self.up2 = nn.ConvTranspose2d(128*2, 128*2, kernel_size=2, stride=2)
        self.up3 = nn.ConvTranspose2d(64*2, 64*2, kernel_size=2, stride=2)
        self.up4 = nn.ConvTranspose2d(32*2, 32*2, kernel_size=2, stride=2)

        self.convp0 = nn.Sequential(nn.Conv2d(256*3*2, 256*2, 3, 1, 1 ), nn.ReLU())
        self.convp0_2 =  nn.Sequential(nn.Conv2d(256*2, 256*2, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(256, 256) #

        self.convp1 = nn.Sequential(nn.Conv2d(128*3*2, 128*2, 3, 1, 1 ), nn.ReLU())
        self.convp1_2 = nn.Sequential(nn.Conv2d(128*2, 128*2, 3, 1, 1), nn.ReLU())# CSPLayer_decoder(128, 128) # 

        self.convp2 = nn.Sequential(nn.Conv2d(64*3*2, 64*2, 3, 1, 1), nn.ReLU())
        self.convp2_2 =  nn.Sequential(nn.Conv2d(64*2, 64*2, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(64, 64) # 

        self.convp3 = nn.Sequential(nn.Conv2d(32*3*2, 32*2, 3, 1, 1), nn.ReLU())
        self.convp3_2 =  nn.Sequential(nn.Conv2d(32*2, 32*2, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(32, 32) #
        
        self.convp4 =nn.Sequential(nn.Conv2d(16*3*2, 16*2, 3, 1, 1), nn.ReLU())
        self.convp4_2 =  nn.Sequential(nn.Conv2d(16*2, 16, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(16, 16) #

        self.final1=nn.Conv2d(16, 1, 1)

    def forward(self, encoder_c):
        u1_4,u1_3,u1_2,u1_1 = encoder_c

        up2=self.up2(u1_4)
        final2=self.convp2(torch.cat([up2,u1_3],1) )
        final2=self.convp2_2(final2)

        up3=self.up3(final2)
        final3=self.convp3(torch.cat([up3, u1_2],1) )
        final3=self.convp3_2(final3)

        up4=self.up4(final3)
        final4=self.convp4(torch.cat([up4,u1_1],1) )
        final4=self.convp4_2(final4)

        result1 = self.final1(final4)
        return result1 

class Decoder_hrnet(nn.Module):  ##带有跳跃连接的普通Unet解码网络 
    def __init__(self, aux=True):
        self.aux = aux
        super(Decoder_hrnet, self).__init__()

        self.relu = nn.ReLU()
        # self.up0 = nn.ConvTranspose2d(512, 512, kernel_size=2, stride=2)
        self.up1 = nn.ConvTranspose2d(256, 256, kernel_size=2, stride=2)
        self.up2 = nn.ConvTranspose2d(256, 256, kernel_size=2, stride=2)
        self.up3 = nn.ConvTranspose2d(256, 256, kernel_size=2, stride=2)

        self.convp1 = nn.Sequential(nn.Conv2d(512, 256, 3, 1, 1 ), nn.ReLU())
        self.convp1_2 = nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1), nn.ReLU())# CSPLayer_decoder(128, 128) # 

        self.convp2 = nn.Sequential(nn.Conv2d(512, 256, 3, 1, 1), nn.ReLU())
        self.convp2_2 =  nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(64, 64) # 

        self.convp3 = nn.Sequential(nn.Conv2d(512, 256, 3, 1, 1), nn.ReLU())
        self.convp3_2 =  nn.Sequential(nn.Conv2d(256, 256, 3, 1, 1), nn.ReLU())#CSPLayer_decoder(32, 32) #

        self.final1=nn.Conv2d(256, 1, 1)

    def forward(self, encoder_c):
        x1, u1_4,u1_3,u1_2 = encoder_c  #8 16 32 64 

        up1=self.up1(x1)# 8-16
        final1=self.convp1(torch.cat([up1,u1_4],1) )
        final1=self.convp1_2(final1)
        up2=self.up2(final1)

        final2=self.convp2(torch.cat([up2,u1_3],1) )
        final2=self.convp2_2(final2)

        up3=self.up3(final2)
        final3=self.convp3(torch.cat([up3, u1_2],1) )
        final3=self.convp3_2(final3)


        result1 = self.final1(final3)
        return result1 


