"""Dual-branch U-Net for Sentinel-1 and Sentinel-2."""

import torch
from torch import nn
from torch.nn import functional as F


class SKBlock(nn.Module):
    expansion = 2

    def __init__(self, planes, stride=1, downsample=None):
        super(SKBlock, self).__init__()
        self.conv1 = nn.Sequential(nn.Conv2d(planes, planes // 2, 1, 1, 0, bias=False), nn.BatchNorm2d(planes // 2), nn.ReLU(inplace=True))
        self.conv3 = nn.Sequential(nn.Conv2d(planes // 2, planes, 1, 1, 0, bias=False), nn.BatchNorm2d(planes))
        self.relu = nn.ReLU(inplace=True)
        self.downsample = downsample
        self.conv = nn.Sequential(nn.Conv2d(planes, planes // 2, 3, 1, 1))

    def forward(self, t1, t2):
        input = torch.cat([t1, t2], 1)
        shortcut = input
        output = self.conv1(input)
        output = self.conv3(output)
        if self.downsample is not None:
            shortcut = self.downsample(input)
        output += shortcut
        output = self.conv(output)
        return self.relu(output)


class ResidualBlock(nn.Module):

    def __init__(self, inchannel, outchannel, stride=1, shortcut=None):
        super(ResidualBlock, self).__init__()
        self.left = nn.Sequential(nn.Conv2d(inchannel, outchannel, 3, stride, 1, bias=False), nn.BatchNorm2d(outchannel), nn.ReLU(inplace=True), nn.Conv2d(outchannel, outchannel, 3, 1, 1, bias=False), nn.BatchNorm2d(outchannel))
        self.right = shortcut

    def forward(self, x):
        out = self.left(x)
        if self.right is None:
            residual = x
        else:
            residual = self.right(x)
        out += residual
        return F.relu(out)


class Encoder_resnet_attention(nn.Module):

    def __init__(self, s1_channel=2, s2_channel=4):
        super(Encoder_resnet_attention, self).__init__()
        self.pre_sen1 = nn.Sequential(nn.Conv2d(s1_channel, 16, 3, 1, 1, bias=False), nn.BatchNorm2d(16), nn.ReLU())
        self.pre_sen2 = nn.Sequential(nn.Conv2d(s2_channel, 16, 3, 1, 1, bias=False), nn.BatchNorm2d(16), nn.ReLU())
        self.layer1_1 = self.make_layer(16, 32, 2, stride=2)
        self.layer2_1 = self.make_layer(16, 32, 2, stride=2)
        self.layer1_2 = self.make_layer(32, 64, 2, stride=2)
        self.layer2_2 = self.make_layer(32, 64, 2, stride=2)
        self.layer1_3 = self.make_layer(64, 128, 2, stride=2)
        self.layer2_3 = self.make_layer(64, 128, 2, stride=2)
        self.layer1_4 = self.make_layer(128, 256, 2, stride=2)
        self.layer2_4 = self.make_layer(128, 256, 2, stride=2)
        self.SELayer1_1 = SKBlock(32)
        self.SELayer2_1 = SKBlock(32)
        self.SELayer1_2 = SKBlock(64)
        self.SELayer2_2 = SKBlock(64)
        self.SELayer1_3 = SKBlock(128)
        self.SELayer2_3 = SKBlock(128)
        self.SELayer1_4 = SKBlock(256)
        self.SELayer2_4 = SKBlock(256)
        self.SELayer1_5 = SKBlock(512)
        self.SELayer2_5 = SKBlock(512)

    def make_layer(self, inchannel, outchannel, block_num, stride=1):
        shortcut = nn.Sequential(nn.Conv2d(inchannel, outchannel, 1, stride, bias=False), nn.BatchNorm2d(outchannel))
        layers = []
        layers.append(ResidualBlock(inchannel, outchannel, stride, shortcut))
        for i in range(1, block_num):
            layers.append(ResidualBlock(outchannel, outchannel))
        return nn.Sequential(*layers)

    def forward(self, sentinel1, sentinel2, mutual):
        x1_1 = self.pre_sen1(sentinel1)
        x2_1 = self.pre_sen2(sentinel2)
        x1_2 = self.layer1_1(x1_1)
        x2_2 = self.layer2_1(x2_1)
        x1_3 = self.layer1_2(x1_2)
        x2_3 = self.layer2_2(x2_2)
        x1_4 = self.layer1_3(x1_3)
        x2_4 = self.layer2_3(x2_3)
        if mutual:
            new4 = self.SELayer1_4(x1_4, x2_4)
            new4_2 = self.SELayer2_4(x1_4, x2_4)
            x1_4 = new4 + x1_4
            x2_4 = new4_2 + x2_4
        x1_5 = self.layer1_4(x1_4)
        x2_5 = self.layer2_4(x2_4)
        if mutual:
            new5 = self.SELayer1_5(x1_5, x2_5)
            new5_2 = self.SELayer2_5(x1_5, x2_5)
            x1_5 = new5 + x1_5
            x2_5 = new5_2 + x2_5
        return ([x1_5, x2_5], [x1_4, x2_4], [x1_3, x2_3], [x1_2, x2_2], [x1_1, x2_1])


class Decoder_basic(nn.Module):

    def __init__(self, num_classes=1):
        super(Decoder_basic, self).__init__()
        self.relu = nn.ReLU()
        self.up1 = nn.ConvTranspose2d(256, 256, kernel_size=2, stride=2)
        self.up2 = nn.ConvTranspose2d(128, 128, kernel_size=2, stride=2)
        self.up3 = nn.ConvTranspose2d(64, 64, kernel_size=2, stride=2)
        self.up4 = nn.ConvTranspose2d(32, 32, kernel_size=2, stride=2)
        self.convp1 = nn.Sequential(nn.Conv2d(384, 128, 3, 1, 1), nn.ReLU())
        self.convp1_2 = nn.Sequential(nn.Conv2d(128, 128, 3, 1, 1), nn.ReLU())
        self.convp2 = nn.Sequential(nn.Conv2d(192, 64, 3, 1, 1), nn.ReLU())
        self.convp2_2 = nn.Sequential(nn.Conv2d(64, 64, 3, 1, 1), nn.ReLU())
        self.convp3 = nn.Sequential(nn.Conv2d(96, 32, 3, 1, 1), nn.ReLU())
        self.convp3_2 = nn.Sequential(nn.Conv2d(32, 32, 3, 1, 1), nn.ReLU())
        self.convp4 = nn.Sequential(nn.Conv2d(48, 16, 3, 1, 1), nn.ReLU())
        self.convp4_2 = nn.Sequential(nn.Conv2d(16, 16, 3, 1, 1), nn.ReLU())
        self.final1 = nn.Sequential(nn.Conv2d(16, num_classes, 1), nn.ReLU())

    def forward(self, encoder_c):
        x1, u1_4, u1_3, u1_2, u1_1 = encoder_c
        up1 = self.up1(x1)
        final1 = self.convp1(torch.cat([up1, u1_4], 1))
        final1 = self.convp1_2(final1)
        up2 = self.up2(final1)
        final2 = self.convp2(torch.cat([up2, u1_3], 1))
        final2 = self.convp2_2(final2)
        up3 = self.up3(final2)
        final3 = self.convp3(torch.cat([up3, u1_2], 1))
        final3 = self.convp3_2(final3)
        up4 = self.up4(final3)
        final4 = self.convp4(torch.cat([up4, u1_1], 1))
        final4 = self.convp4_2(final4)
        result1 = self.final1(final4)
        return result1


class Unet_basic_plus_bySEnet(nn.Module):

    def __init__(self, aux=True, s1_band=2, s2_band=4, uis_class=2):
        self.aux = aux
        super(Unet_basic_plus_bySEnet, self).__init__()
        self.sen = Encoder_resnet_attention(s1_channel=s1_band, s2_channel=s2_band)
        self.de2_bh = Decoder_basic(num_classes=1)
        self.de2_uis = Decoder_basic(num_classes=uis_class)

    def forward(self, sentinel1, sentinel2, mutual=True):
        a1, a2, a3, a4, a5 = self.sen(sentinel1, sentinel2, mutual)
        sen1_encoder = [a1[0], a2[0], a3[0], a4[0], a5[0]]
        sen2_encoder = [a1[1], a2[1], a3[1], a4[1], a5[1]]
        sentinel2_bh = self.de2_bh(sen1_encoder)
        sentinel2_uis = self.de2_uis(sen2_encoder)
        return (sentinel2_bh, sentinel2_uis)
