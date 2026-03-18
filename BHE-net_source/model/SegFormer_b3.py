import torch
import torch.nn as nn
import torch.nn.functional as F
from pytorch_toolbelt.modules import MixVisionTransformer



# --- Refine Block (with SKBlock) ---
class RefineBlock(nn.Module):
    def __init__(self, in_channels, skip_channels, out_channels):
        super().__init__()
        self.conv1 = nn.Conv2d(in_channels + skip_channels, out_channels, kernel_size=3, padding=1)
        self.bn1 = nn.BatchNorm2d(out_channels)
        self.relu = nn.ReLU(inplace=True)
        self.sk = SKBlock(out_channels)

    def forward(self, x, skip):
        x = F.interpolate(x, size=skip.shape[-2:], mode='bilinear', align_corners=False)
        x = torch.cat([x, skip], dim=1)
        x = self.conv1(x)
        x = self.bn1(x)
        x = self.relu(x)
        x = self.sk(x)
        return x

#
# -------------------------------
# Selective Kernel Block
# -------------------------------
class SKBlock(nn.Module):
    def __init__(self, channels, reduction=16):
        super(SKBlock, self).__init__()
        self.conv3x3 = nn.Conv2d(channels, channels, kernel_size=3, padding=1)
        self.conv5x5 = nn.Conv2d(channels, channels, kernel_size=5, padding=2)

        self.fc1 = nn.Conv2d(channels, channels // reduction, kernel_size=1)
        self.fc2 = nn.Conv2d(channels // reduction, channels * 2, kernel_size=1)

        self.softmax = nn.Softmax(dim=1)

    def forward(self, x):
        # Two paths
        x3 = self.conv3x3(x)
        x5 = self.conv5x5(x)

        # Fuse for attention
        u = x3 + x5
        s = F.adaptive_avg_pool2d(u, 1)
        z = F.relu(self.fc1(s))
        a_b = self.fc2(z).reshape(x.shape[0], 2, -1, 1, 1)
        a_b = self.softmax(a_b)

        # Split attention weights
        a3 = a_b[:, 0, :, :, :]
        a5 = a_b[:, 1, :, :, :]

        # Fuse output
        out = a3 * x3 + a5 * x5
        return out

class BoostedSegFormer(nn.Module):
    def __init__(self, s1_band=4, s2_band=10, uis_class=2, encoder_name='MiT-B3', pretrained=False):
        super().__init__()

        # Define embed dimensions for MiT-B3
        embed_dims = [64, 128, 256, 512]  # Ensure this matches MiT-B3 specifications

        # Initialize the encoder for Sentinel-1 and Sentinel-2 (using MiT-B3 here)
        self.encoder = MixVisionTransformer(in_channels=s1_band)
        self.encoder_s2 = MixVisionTransformer(in_channels=s2_band)

        # Adjust the input convolution layers for MiT-B3 if needed
        self.encoder.patch_embed1.proj = nn.Conv2d(
            s1_band, self.encoder.patch_embed1.proj.out_channels,
            kernel_size=self.encoder.patch_embed1.proj.kernel_size,
            stride=self.encoder.patch_embed1.proj.stride,
            padding=self.encoder.patch_embed1.proj.padding,
            bias=self.encoder.patch_embed1.proj.bias is not None
        )

        self.encoder_s2.patch_embed1.proj = nn.Conv2d(
            s2_band, self.encoder_s2.patch_embed1.proj.out_channels,
            kernel_size=self.encoder_s2.patch_embed1.proj.kernel_size,
            stride=self.encoder_s2.patch_embed1.proj.stride,
            padding=self.encoder_s2.patch_embed1.proj.padding,
            bias=self.encoder_s2.patch_embed1.proj.bias is not None
        )

        # Define fusion modules (CrossAttentionFusion)
        self.fusions = nn.ModuleList([
            CrossAttentionFusion(dim) for dim in embed_dims
        ])

        # Simple projection layers to unify channel sizes
        self.linear_c4 = nn.Conv2d(embed_dims[3], 512, kernel_size=1)
        self.linear_c3 = nn.Conv2d(embed_dims[2], 320, kernel_size=1)
        self.linear_c2 = nn.Conv2d(embed_dims[1], 128, kernel_size=1)
        self.linear_c1 = nn.Conv2d(embed_dims[0], 64, kernel_size=1)

        # Refinement blocks (similar to UNet decoder)
        self.refine3 = RefineBlock(512, 320, 320)
        self.refine2 = RefineBlock(320, 128, 128)
        self.refine1 = RefineBlock(128, 64, 64)

        # Heads for each task
        self.head_bh = nn.Sequential(
            nn.Conv2d(64, 32, kernel_size=3, padding=1),
            nn.ReLU(inplace=True),
            nn.Conv2d(32, 1, kernel_size=1)  # Output building height (continuous value)
        )

        self.head_uis = nn.Sequential(
            nn.Conv2d(64, 32, kernel_size=3, padding=1),
            nn.ReLU(inplace=True),
            nn.Conv2d(32, uis_class, kernel_size=1)
        )

    def forward(self, x1, x2=None):
        B = x1.shape[0]

        # Encoder forward pass for Sentinel-1 and Sentinel-2
        outs1 = self.encoder(x1)  # List of [z1, z2, z3, z4]
        outs2 = self.encoder_s2(x2)  # List of [z1_s2, z2_s2, z3_s2, z4_s2]

        # Fusion of features from both encoders
        outs = [self.fusions[i](o1, o2) for i, (o1, o2) in enumerate(zip(outs1, outs2))]

        z1, z2, z3, z4 = outs

        # Project the features to unify the channels
        z1 = self.linear_c1(z1)
        z2 = self.linear_c2(z2)
        z3 = self.linear_c3(z3)
        z4 = self.linear_c4(z4)

        # Decoder with refinement blocks
        x = F.interpolate(z4, size=z3.shape[-2:], mode='bilinear', align_corners=False)
        x = self.refine3(x, z3)

        x = self.refine2(x, z2)
        x = self.refine1(x, z1)

        # Upscale to the original input size and pass through the final head
        x = F.interpolate(x, size=(256, 256), mode='bilinear', align_corners=False)

        # Two heads
        pred_bh = self.head_bh(x)
        pred_uis = self.head_uis(x)

        return pred_bh, pred_uis


    # def __init__(self, s1_band=4, s2_band=10, uis_class=2,
    #              embed_dims=[64, 128, 320, 512], depths=[3, 4, 6, 3], num_heads=[1, 2, 5, 8]):
    #     super().__init__()
    #
    #     self.encoder_s1 = Encoder(s1_band, embed_dims, depths, num_heads)
    #     self.encoder_s2 = Encoder(s2_band, embed_dims, depths, num_heads)
    #
    #     # Projection layers
    #     self.linear_c4 = nn.Conv2d(embed_dims[3], 512, kernel_size=1)
    #     self.linear_c3 = nn.Conv2d(embed_dims[2], 320, kernel_size=1)
    #     self.linear_c2 = nn.Conv2d(embed_dims[1], 128, kernel_size=1)
    #     self.linear_c1 = nn.Conv2d(embed_dims[0], 64, kernel_size=1)
    #
    #     # UNet-like refinement decoder
    #     self.refine3 = RefineBlock(512, 320, 320)
    #     self.refine2 = RefineBlock(320, 128, 128)
    #     self.refine1 = RefineBlock(128, 64, 64)
    #
    #     # Heads for each task
    #     self.head_bh = nn.Sequential(
    #         nn.Conv2d(64, 32, kernel_size=3, padding=1),
    #         nn.ReLU(inplace=True),
    #         nn.Conv2d(32, 1, kernel_size=1)
    #     )
    #
    #     self.head_uis = nn.Sequential(
    #         nn.Conv2d(64, 32, kernel_size=3, padding=1),
    #         nn.ReLU(inplace=True),
    #         nn.Conv2d(32, uis_class, kernel_size=1)
    #     )
    #
    # def forward(self, s1, s2):
    #     feats_s1 = self.encoder_s1(s1)
    #     feats_s2 = self.encoder_s2(s2)
    #
    #     # Sum the S1 and S2 features
    #     feats = [f1 + f2 for f1, f2 in zip(feats_s1, feats_s2)]
    #     z1, z2, z3, z4 = feats
    #
    #     # Project feature dimensions
    #     z1 = self.linear_c1(z1)
    #     z2 = self.linear_c2(z2)
    #     z3 = self.linear_c3(z3)
    #     z4 = self.linear_c4(z4)
    #
    #     # UNet-like decoder
    #     x = F.interpolate(z4, size=z3.shape[-2:], mode='bilinear', align_corners=False)
    #     x = self.refine3(x, z3)
    #     x = self.refine2(x, z2)
    #     x = self.refine1(x, z1)
    #
    #     # Upsample to input size (assume 4x downscale originally)
    #     x = F.interpolate(x, scale_factor=4, mode='bilinear', align_corners=False)
    #
    #     # Two heads
    #     pred_bh = self.head_bh(x)
    #     pred_uis = self.head_uis(x)
    #
    #     return pred_bh, pred_uis


class CrossAttentionFusion(nn.Module):
    def __init__(self, dim):
        super().__init__()
        self.query = nn.Conv2d(dim, dim, kernel_size=1)
        self.key = nn.Conv2d(dim, dim, kernel_size=1)
        self.value = nn.Conv2d(dim, dim, kernel_size=1)
        self.softmax = nn.Softmax(dim=-1)

    def forward(self, x1, x2):
        B, C, H, W = x1.shape
        q = self.query(x1).flatten(2).transpose(1, 2)  # (B, HW, C)
        k = self.key(x2).flatten(2)                    # (B, C, HW)
        v = self.value(x2).flatten(2).transpose(1, 2)  # (B, HW, C)

        attn = self.softmax(q @ k)  # (B, HW, HW)
        out = attn @ v  # (B, HW, C)
        out = out.transpose(1, 2).reshape(B, C, H, W)
        return out + x1  # Residual connection


#
# -------------------------------
# Overlapping Patch Embedding
# -------------------------------
class OverlapPatchEmbed(nn.Module):
    def __init__(self, in_channels, embed_dim, patch_size=7, stride=4, padding=3):
        super().__init__()
        self.proj = nn.Conv2d(in_channels, embed_dim, kernel_size=patch_size, stride=stride, padding=padding)
        self.norm = nn.LayerNorm(embed_dim)

    def forward(self, x):
        x = self.proj(x)  # (B, C, H', W')
        _, _, H, W = x.shape
        x = x.flatten(2).transpose(1, 2)  # (B, N, C)
        x = self.norm(x)
        return x, H, W

# -------------------------------
# Residual Transformer Block
# -------------------------------
class ResidualTransformerLayer(nn.Module):
    def __init__(self, d_model, nhead):
        super().__init__()
        self.self_attn = nn.MultiheadAttention(d_model, nhead, batch_first=True)
        self.linear1 = nn.Linear(d_model, d_model * 4)
        self.linear2 = nn.Linear(d_model * 4, d_model)
        self.norm1 = nn.LayerNorm(d_model)
        self.norm2 = nn.LayerNorm(d_model)
        self.dropout = nn.Dropout(0.1)

    def forward(self, x):
        attn_out, _ = self.self_attn(x, x, x)
        x = x + self.dropout(attn_out)
        x = self.norm1(x)

        ffn_out = self.linear2(F.gelu(self.linear1(x)))
        x = x + self.dropout(ffn_out)
        x = self.norm2(x)
        return x
#
# -------------------------------
# Encoder
# -------------------------------
class Encoder(nn.Module):
    def __init__(self, in_channels, embed_dims=[64, 128, 320, 512], depths=[3, 4, 6, 3], num_heads=[1, 2, 5, 8]):
        super().__init__()
        self.patch_embeds = nn.ModuleList()
        self.blocks = nn.ModuleList()
        self.norms = nn.ModuleList()

        input_channels = [in_channels] + embed_dims[:-1]
        patch_sizes = [7, 3, 3, 3]
        strides = [4, 2, 2, 2]
        paddings = [3, 1, 1, 1]

        for i in range(4):
            self.patch_embeds.append(
                OverlapPatchEmbed(
                    in_channels=input_channels[i],
                    embed_dim=embed_dims[i],
                    patch_size=patch_sizes[i],
                    stride=strides[i],
                    padding=paddings[i]
                )
            )
            self.blocks.append(
                nn.Sequential(*[
                    ResidualTransformerLayer(embed_dims[i], num_heads[i])
                    for _ in range(depths[i])
                ])
            )
            self.norms.append(nn.LayerNorm(embed_dims[i]))

    def forward(self, x):
        features = []
        for i in range(4):
            x, H, W = self.patch_embeds[i](x)
            x = self.blocks[i](x)
            x = self.norms[i](x)
            x = x.transpose(1, 2).reshape(-1, x.shape[-1], H, W)
            features.append(x)
        return features
#
# # -------------------------------
# # MLP Decoder Head (better than just interpolate)
# # -------------------------------
# class Decoder(nn.Module):
#     def __init__(self, embed_dims=[64, 128, 320, 512], num_classes=1):
#         super().__init__()
#         self.linear_c = nn.ModuleList([
#             nn.Linear(embed_dim, 256) for embed_dim in embed_dims
#         ])
#
#         self.linear_fuse = nn.Conv2d(256 * 4, 256, kernel_size=1)
#         self.dropout = nn.Dropout2d(0.1)
#         self.pred = nn.Conv2d(256, num_classes, kernel_size=1)
#
#     def forward(self, features):
#         outs = []
#         target_size = features[0].shape[2:]
#
#         for i, x in enumerate(features):
#             B, C, H, W = x.shape
#             x = x.flatten(2).transpose(1, 2)  # (B, H*W, C)
#             x = self.linear_c[i](x)
#             x = x.transpose(1, 2).reshape(B, 256, H, W)
#             x = F.interpolate(x, size=target_size, mode='bilinear', align_corners=False)
#             outs.append(x)
#
#         x = torch.cat(outs, dim=1)
#         x = self.linear_fuse(x)
#         x = self.dropout(x)
#         x = self.pred(x)
#         x = F.interpolate(x, scale_factor=4, mode='bilinear', align_corners=False)
#         return x
#
# # -------------------------------
# # BoostedSegFormer
# # -------------------------------
# class BoostedSegFormer(nn.Module):
#     def __init__(self, s1_band=4, s2_band=10, uis_class=2,
#                  embed_dims=[64, 128, 320, 512], depths=[3, 4, 6, 3], num_heads=[1, 2, 5, 8]):
#         super().__init__()
#         self.encoder_s1 = Encoder(s1_band, embed_dims, depths, num_heads)
#         self.encoder_s2 = Encoder(s2_band, embed_dims, depths, num_heads)
#
#         self.decoder_bh = Decoder(embed_dims, num_classes=1)
#         self.decoder_uis = Decoder(embed_dims, num_classes=uis_class)
#
#     def forward(self, s1, s2):
#         feats_s1 = self.encoder_s1(s1)
#         feats_s2 = self.encoder_s2(s2)
#
#         feats_combined = [f1 + f2 for f1, f2 in zip(feats_s1, feats_s2)]
#
#         pred_bh = self.decoder_bh(feats_combined)
#         pred_uis = self.decoder_uis(feats_combined)
#
#         return pred_bh, pred_uis