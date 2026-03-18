import torch
import torch.nn as nn
import torch.nn.functional as F
from torchsummary import summary


from model.Encoder import Encoder_Unet, Encoder_basic_plus_bySEnet, \
    Encoder_ResNet, Encoder_basic_plus, Encoder_resnet_attention

from model.Decoder import Decoder_basic, Decoder_seg
from model.SK_Attention import SELayer


######   Unet_SEnet  Encoder_basic_plus_bySEnet 
class Unet_basic_plus_bySEnet(nn.Module):  #resenet senet unet
    def __init__(self, aux=True, s1_band=2, s2_band=4, uis_class=2):
        self.aux = aux
        super(Unet_basic_plus_bySEnet, self).__init__()
        self.sen = Encoder_resnet_attention(s1_channel=s1_band, s2_channel=s2_band)

        self.de2_bh = Decoder_basic(num_classes=1)
        self.de2_uis = Decoder_basic(num_classes=uis_class)

    def forward(self, sentinel1, sentinel2, mutul=True):
        a1,a2,a3,a4,a5= self.sen(sentinel1, sentinel2, mutul)
        
        sen1_encoder = [a1[0],a2[0],a3[0],a4[0],a5[0]]
        sen2_encoder = [a1[1],a2[1],a3[1],a4[1],a5[1]]
 
        sentinel2_bh = self.de2_bh(sen1_encoder)
        sentinel2_uis = self.de2_uis(sen2_encoder)

        return sentinel2_bh, sentinel2_uis

######   Unet_basic
class Unet_basic(nn.Module):
    def __init__(self, s1_band=2, s2_band=4, uis_class=2):

        super(Unet_basic, self).__init__()
        self.sen1 = Encoder_Unet(in_channels=s1_band)
        self.sen2 = Encoder_Unet(in_channels=s2_band)

        self.de_bh = Decoder_basic(num_classes=1)
        self.de_uis = Decoder_basic(num_classes=uis_class)


    def forward(self,sentinel1, sentinel2, mutul=True):
        sen1_encoder = self.sen1(sentinel1) #256*16*16
        sen2_encoder = self.sen2(sentinel2)

        # center, conv4, conv3, conv2, conv1
        # center: [b,256,16,16]
        # x4: [b,128,32,32]
        # x3: [b,64,64,64]
        # x2: [b,32,128,128]
        # x1: [b,16,256,256]

        sentinel1_bh= self.de_bh(sen1_encoder)
        sentinel2_uis= self.de_uis(sen2_encoder)

        return sentinel1_bh, sentinel2_uis

class Unet_Resnet(nn.Module):
    def __init__(self, s1_band=2, s2_band=4, uis_class=2):
        super(Unet_Resnet, self).__init__()
        self.sen1 = Encoder_ResNet(in_channels=s1_band)
        self.sen2 = Encoder_ResNet(in_channels=s2_band)

        self.de_bh= Decoder_basic(num_classes=1)
        self.de_uis = Decoder_basic(num_classes=uis_class)
        

    def forward(self, sentinel1, sentinel2, mutul=True):
        sen1_encoder = self.sen1(sentinel1)
        sen2_encoder = self.sen2(sentinel2)

        # center, conv4, conv3, conv2, conv1
        # center: [b,256,16,16]
        # x4: [b,128,32,32]
        # x3: [b,64,64,64]
        # x2: [b,32,128,128]
        # x1: [b,16,256,256]

        sentinel1_bh = self.de_bh(sen1_encoder)
        sentinel2_uis = self.de_uis(sen2_encoder)

        return sentinel1_bh, sentinel2_uis



if __name__ == '__main__':

    
    model = Unet_Resnet()
    # summary(model, (3, 256, 256))
    s1 = torch.randn([1,2,256,256]).to('cpu')
    s2 = torch.randn([1,4,256,256]).to('cpu')

    bh, uis = model(s1, s2)

    print(bh.shape)

