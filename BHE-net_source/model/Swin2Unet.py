import torch
import torch.nn as nn
import timm

class SwinV2Encoder(nn.Module):
    def __init__(self, img_size=256, in_chans=3, model_name="swinv2_base_window8_256"):
        super(SwinV2Encoder, self).__init__()
        self.backbone = timm.create_model(model_name, pretrained=True, in_chans=in_chans)
        self.img_size = img_size

    def forward(self, x):
        features = self.backbone.forward_features(x)
        if isinstance(features, (list, tuple)):
            features = features[-1]  # 마지막 feature만 가져오기

        # !! 중요: Swin은 (B, H, W, C) 반환하므로 permute 해줘야 함
        features = features.permute(0, 3, 1, 2)  # (B, C, H, W)
        return features

import torch
import torch.nn as nn

class AdvancedDecoder(nn.Module):
    def __init__(self, embed_dim, num_classes):
        super(AdvancedDecoder, self).__init__()

        self.up1 = nn.ConvTranspose2d(embed_dim, embed_dim // 2, kernel_size=2, stride=2)  # 8x8 -> 16x16
        self.up2 = nn.ConvTranspose2d(embed_dim // 2, embed_dim // 4, kernel_size=2, stride=2)  # 16x16 -> 32x32
        self.up3 = nn.ConvTranspose2d(embed_dim // 4, embed_dim // 8, kernel_size=2, stride=2)  # 32x32 -> 64x64
        self.up4 = nn.ConvTranspose2d(embed_dim // 8, embed_dim // 16, kernel_size=2, stride=2)  # 64x64 -> 128x128
        self.up5 = nn.ConvTranspose2d(embed_dim // 16, embed_dim // 32, kernel_size=2, stride=2)  # 128x128 -> 256x256

        self.final_conv = nn.Conv2d(embed_dim // 32, num_classes, kernel_size=1)

    def forward(self, x):
        x = self.up1(x)
        x = self.up2(x)
        x = self.up3(x)
        x = self.up4(x)
        x = self.up5(x)
        x = self.final_conv(x)
        return x

class SwinV2Unet(nn.Module):
    def __init__(self, s1_band=2, s2_band=4, uis_class=2, img_size=384, model_name="swin_large_patch4_window12_384"):
        super(SwinV2Unet, self).__init__()

        self.sen1 = SwinV2Encoder(img_size=img_size, in_chans=s1_band, model_name=model_name)
        self.sen2 = SwinV2Encoder(img_size=img_size, in_chans=s2_band, model_name=model_name)

        embed_dim = 1024  # swin_large_patch4_window12_384 1024 output

        self.de_bh = AdvancedDecoder(embed_dim=embed_dim, num_classes=1)
        self.de_uis = AdvancedDecoder(embed_dim=embed_dim, num_classes=uis_class)

    def forward(self, sentinel1, sentinel2):
        sen1_features = self.sen1(sentinel1)
        sen2_features = self.sen2(sentinel2)

        pred_bh = self.de_bh(sen1_features)
        pred_uis = self.de_uis(sen2_features)

        return pred_bh, pred_uis

if __name__ == '__main__':
    # 테스트
    model = SwinV2Unet(s1_band=2, s2_band=4, uis_class=2)

    s1 = torch.randn(1, 2, 256, 256)  # Sentinel-1
    s2 = torch.randn(1, 4, 256, 256)  # Sentinel-2

    bh, uis = model(s1, s2)
    print(f"Building Height output shape: {bh.shape}")  # torch.Size([1, 1, 256, 256])
    print(f"Urban Index output shape: {uis.shape}")    # torch.Size([1, 2, 256, 256])
