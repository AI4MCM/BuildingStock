import torch
import torch.nn as nn
import torch.nn.functional as F


# SegFormer Encoder based on Vision Transformer (ViT)
class SegFormerEncoder(nn.Module):
    def __init__(self, in_channels=2, embed_dim=64, num_layers=6, num_heads=4, patch_size=16):
        super(SegFormerEncoder, self).__init__()

        # Patch embedding: Convert image to patches
        self.patch_embed = nn.Conv2d(in_channels, embed_dim, kernel_size=patch_size, stride=patch_size)

        # Transformer Encoder layers
        self.transformer_blocks = nn.ModuleList([
            nn.TransformerEncoderLayer(d_model=embed_dim, nhead=num_heads)
            for _ in range(num_layers)
        ])

        self.patch_size = patch_size
        self.embed_dim = embed_dim

    def forward(self, x):
        # Convert image to patches
        x = self.patch_embed(x)  # [batch_size, embed_dim, H/patch_size, W/patch_size]
        H, W = x.shape[2], x.shape[3]
        x = x.flatten(2).transpose(1, 2)  # [batch_size, seq_len, embed_dim]

        for layer in self.transformer_blocks:
            x = layer(x)

        # Save spatial size for decoder
        return x, (H, W)


class SegFormerDecoder(nn.Module):
    def __init__(self, embed_dim, num_classes):
        super(SegFormerDecoder, self).__init__()
        self.embed_dim = embed_dim

        self.linear_proj = nn.Linear(embed_dim, embed_dim)

        self.deconv1 = nn.ConvTranspose2d(embed_dim, embed_dim // 2, kernel_size=2, stride=2)
        self.deconv2 = nn.ConvTranspose2d(embed_dim // 2, embed_dim // 4, kernel_size=2, stride=2)
        self.final_conv = nn.Conv2d(embed_dim // 4, num_classes, kernel_size=1)

    def forward(self, x, spatial_size):
        H, W = spatial_size
        B, seq_len, embed_dim = x.shape

        # Project features and reshape back to [B, embed_dim, H, W]
        x = self.linear_proj(x)
        x = x.transpose(1, 2).contiguous().view(B, embed_dim, H, W)

        x = self.deconv1(x)
        x = self.deconv2(x)
        x = self.final_conv(x)

        # Upsample to 256x256 if needed
        x = F.interpolate(x, size=(256, 256), mode='bilinear', align_corners=False)

        return x


# Full SegFormer Model using Encoder and Decoder
class SegFormer(nn.Module):
    def __init__(self, s1_band=2, s2_band=4, uis_class=2, embed_dim=64, num_layers=6, num_heads=4, img_size=(256, 256)):
        super(SegFormer, self).__init__()

        # SegFormer encoder for Sentinel-1 and Sentinel-2
        self.sen1 = SegFormerEncoder(in_channels=s1_band, embed_dim=embed_dim, num_layers=num_layers, num_heads=num_heads)
        self.sen2 = SegFormerEncoder(in_channels=s2_band, embed_dim=embed_dim, num_layers=num_layers, num_heads=num_heads)

        # Decoders
        self.de_bh = SegFormerDecoder(embed_dim=embed_dim, num_classes=1)
        self.de_uis = SegFormerDecoder(embed_dim=embed_dim, num_classes=uis_class)

    def forward(self, sentinel1, sentinel2):
        sen1_feat, sen1_spatial = self.sen1(sentinel1)
        sen2_feat, sen2_spatial = self.sen2(sentinel2)

        sentinel1_bh = self.de_bh(sen1_feat, sen1_spatial)
        sentinel2_uis = self.de_uis(sen2_feat, sen2_spatial)

        return sentinel1_bh, sentinel2_uis


# Example
if __name__ == '__main__':
    model = SegFormer(s1_band=2, s2_band=4, uis_class=2, embed_dim=64, num_layers=6, num_heads=4)
    s1 = torch.randn([1, 2, 256, 256])
    s2 = torch.randn([1, 4, 256, 256])

    bh, uis = model(s1, s2)
    print(f"bh shape: {bh.shape}")   # [1, 1, 256, 256]
    print(f"uis shape: {uis.shape}") # [1, 2, 256, 256]