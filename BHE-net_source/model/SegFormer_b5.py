# Upgraded Boosted SegFormer to near-official MiT (Mix Transformer)

import torch
import torch.nn as nn
import torch.nn.functional as F


class OverlapPatchEmbedding(nn.Module):
    def __init__(self, in_channels, embed_dim, patch_size=7, stride=4, padding=3):
        super().__init__()
        self.proj = nn.Conv2d(in_channels, embed_dim, kernel_size=patch_size, stride=stride, padding=padding)
        self.norm = nn.LayerNorm(embed_dim)

    def forward(self, x):
        x = self.proj(x)  # [B, embed_dim, H', W']
        H, W = x.shape[2], x.shape[3]
        x = x.flatten(2).transpose(1, 2)  # [B, HW, embed_dim]
        x = self.norm(x)
        return x, (H, W)


class EfficientSelfAttention(nn.Module):
    def __init__(self, dim, num_heads=8, sr_ratio=1):
        super().__init__()
        self.num_heads = num_heads
        self.sr_ratio = sr_ratio
        self.scale = (dim // num_heads) ** -0.5

        self.q = nn.Linear(dim, dim)
        self.kv = nn.Linear(dim, dim * 2)

        if sr_ratio > 1:
            self.sr = nn.Conv2d(dim, dim, kernel_size=sr_ratio, stride=sr_ratio)
            self.norm = nn.LayerNorm(dim)

        self.proj = nn.Linear(dim, dim)

    def forward(self, x, H, W):
        B, N, C = x.shape

        q = self.q(x).reshape(B, N, self.num_heads, C // self.num_heads).transpose(1, 2)  # [B, heads, N, C//heads]

        if self.sr_ratio > 1:
            x_ = x.transpose(1, 2).reshape(B, C, H, W)
            x_ = self.sr(x_).reshape(B, C, -1).transpose(1, 2)
            x_ = self.norm(x_)
            kv = self.kv(x_).reshape(B, -1, 2, self.num_heads, C // self.num_heads).permute(2, 0, 3, 1, 4)
        else:
            kv = self.kv(x).reshape(B, -1, 2, self.num_heads, C // self.num_heads).permute(2, 0, 3, 1, 4)

        k, v = kv[0], kv[1]
        attn = (q @ k.transpose(-2, -1)) * self.scale
        attn = attn.softmax(dim=-1)

        out = (attn @ v).transpose(1, 2).reshape(B, N, C)
        out = self.proj(out)

        return out


class TransformerBlock(nn.Module):
    def __init__(self, dim, num_heads, mlp_ratio=4., sr_ratio=1):
        super().__init__()
        self.norm1 = nn.LayerNorm(dim)
        self.attn = EfficientSelfAttention(dim, num_heads=num_heads, sr_ratio=sr_ratio)
        self.norm2 = nn.LayerNorm(dim)

        self.mlp = nn.Sequential(
            nn.Linear(dim, int(dim * mlp_ratio)),
            nn.GELU(),
            nn.Linear(int(dim * mlp_ratio), dim)
        )

    def forward(self, x, H, W):
        x = x + self.attn(self.norm1(x), H, W)
        x = x + self.mlp(self.norm2(x))
        return x


class SegFormerEncoder(nn.Module):
    def __init__(self, in_channels=3, embed_dims=[64, 128, 256, 512], num_heads=[1, 2, 4, 8], depths=[2, 2, 2, 2], sr_ratios=[8, 4, 2, 1]):
        super().__init__()

        self.patch_embed1 = OverlapPatchEmbedding(in_channels, embed_dims[0], patch_size=7, stride=4, padding=3)
        self.patch_embed2 = OverlapPatchEmbedding(embed_dims[0], embed_dims[1], patch_size=3, stride=2, padding=1)
        self.patch_embed3 = OverlapPatchEmbedding(embed_dims[1], embed_dims[2], patch_size=3, stride=2, padding=1)
        self.patch_embed4 = OverlapPatchEmbedding(embed_dims[2], embed_dims[3], patch_size=3, stride=2, padding=1)

        self.block1 = nn.ModuleList([TransformerBlock(embed_dims[0], num_heads[0], sr_ratio=sr_ratios[0]) for _ in range(depths[0])])
        self.block2 = nn.ModuleList([TransformerBlock(embed_dims[1], num_heads[1], sr_ratio=sr_ratios[1]) for _ in range(depths[1])])
        self.block3 = nn.ModuleList([TransformerBlock(embed_dims[2], num_heads[2], sr_ratio=sr_ratios[2]) for _ in range(depths[2])])
        self.block4 = nn.ModuleList([TransformerBlock(embed_dims[3], num_heads[3], sr_ratio=sr_ratios[3]) for _ in range(depths[3])])

    def forward(self, x):
        outs = []

        x, (H, W) = self.patch_embed1(x)
        for blk in self.block1:
            x = blk(x, H, W)
        outs.append(x)

        x, (H, W) = self.patch_embed2(x.transpose(1, 2).reshape(x.size(0), -1, H, W))
        for blk in self.block2:
            x = blk(x, H, W)
        outs.append(x)

        x, (H, W) = self.patch_embed3(x.transpose(1, 2).reshape(x.size(0), -1, H, W))
        for blk in self.block3:
            x = blk(x, H, W)
        outs.append(x)

        x, (H, W) = self.patch_embed4(x.transpose(1, 2).reshape(x.size(0), -1, H, W))
        for blk in self.block4:
            x = blk(x, H, W)
        outs.append(x)

        return outs


class SegFormerDecoder(nn.Module):
    def __init__(self, embed_dims=[64, 128, 256, 512], num_classes=1):
        super().__init__()

        self.linear_c4 = nn.Linear(embed_dims[3], 256)
        self.linear_c3 = nn.Linear(embed_dims[2], 256)
        self.linear_c2 = nn.Linear(embed_dims[1], 256)
        self.linear_c1 = nn.Linear(embed_dims[0], 256)

        self.fusion = nn.Conv2d(256 * 4, 256, kernel_size=1)
        self.pred = nn.Conv2d(256, num_classes, kernel_size=1)

    def forward(self, features):
        c1, c2, c3, c4 = features

        n, _, hw1 = c1.shape
        n, _, hw2 = c2.shape
        n, _, hw3 = c3.shape
        n, _, hw4 = c4.shape

        p1 = self.linear_c1(c1).transpose(1, 2).reshape(n, 256, int(hw1**0.5), int(hw1**0.5))
        p2 = self.linear_c2(c2).transpose(1, 2).reshape(n, 256, int(hw2**0.5), int(hw2**0.5))
        p3 = self.linear_c3(c3).transpose(1, 2).reshape(n, 256, int(hw3**0.5), int(hw3**0.5))
        p4 = self.linear_c4(c4).transpose(1, 2).reshape(n, 256, int(hw4**0.5), int(hw4**0.5))

        p4 = F.interpolate(p4, size=p1.shape[-2:], mode='bilinear', align_corners=False)
        p3 = F.interpolate(p3, size=p1.shape[-2:], mode='bilinear', align_corners=False)
        p2 = F.interpolate(p2, size=p1.shape[-2:], mode='bilinear', align_corners=False)

        x = torch.cat([p1, p2, p3, p4], dim=1)
        x = self.fusion(x)
        x = self.pred(x)
        x = F.interpolate(x, size=(256, 256), mode='bilinear', align_corners=False)

        return x


class SegFormer(nn.Module):
    def __init__(self, s1_band=2, s2_band=4, uis_class=2):
        super().__init__()
        embed_dims = [64, 128, 256, 512]

        self.encoder_s1 = SegFormerEncoder(in_channels=s1_band, embed_dims=embed_dims)
        self.encoder_s2 = SegFormerEncoder(in_channels=s2_band, embed_dims=embed_dims)

        self.decoder_bh = SegFormerDecoder(embed_dims=embed_dims, num_classes=1)
        self.decoder_uis = SegFormerDecoder(embed_dims=embed_dims, num_classes=uis_class)

    def forward(self, sentinel1, sentinel2):
        feat1 = self.encoder_s1(sentinel1)
        feat2 = self.encoder_s2(sentinel2)

        bh_pred = self.decoder_bh(feat1)
        uis_pred = self.decoder_uis(feat2)

        return bh_pred, uis_pred


if __name__ == '__main__':
    model = SegFormer(s1_band=2, s2_band=4, uis_class=2)
    s1 = torch.randn(1, 2, 256, 256)
    s2 = torch.randn(1, 4, 256, 256)

    bh, uis = model(s1, s2)
    print(bh.shape)  # [1, 1, 256, 256]
    print(uis.shape)  # [1, 2, 256, 256]
