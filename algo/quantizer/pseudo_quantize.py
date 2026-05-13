import torch

from tqdm import tqdm
from typing import Optional
from quantizer.pre_quant import get_blocks, get_named_linears


@torch.no_grad()
def pseudo_quantize_model_weight(
    model, w_bit: int = 4, zero_point: bool = False, group_size=None
):
    layers = get_blocks(model)
    for i in tqdm(range(len(layers)), desc="pseudo weight quantization..."):
        named_linears = get_named_linears(layers[i])
        for n, m in named_linears.items():
            m.weight.data = pseudo_quantize_tensor(
                m.weight.data, w_bit, zero_point, group_size
            )
    return model


@torch.no_grad()
def pseudo_quantize_tensor(
    weight, wq_bits: int = 4, zero_point: bool = False, group_size: Optional[int] = None
):
    K, C = weight.size()
    if group_size is not None and group_size > 0:
        remainder = C % group_size
        if remainder != 0:
            pad_len = group_size - remainder
            weight_padded = torch.nn.functional.pad(weight, (0, pad_len), "constant", 0)
        else:
            weight_padded = weight
            pad_len = 0
    else:
        weight_padded = weight
        pad_len = 0

    if zero_point:
        w_quant = pseudo_zero_point_quant_core(weight_padded, wq_bits, group_size)
    else:
        w_quant = pseudo_symm_quant_core(weight_padded, wq_bits, group_size)

    if pad_len > 0:
        w_quant = w_quant[:, :C]

    return w_quant



@torch.no_grad()
def pseudo_symm_quant_core(w_fp16, wq_bits: int = 4, group_size: Optional[int] = None):
    """Symmetric INT quantization (Helper function)."""
    if (group_size is None) or (group_size <= 0):
        w_fp16_new = w_fp16
        scale_shape = w_fp16.shape  # Per-tensor/channel scale
    else:
        K, C_padded = w_fp16.size()
        NUM_GROUP = C_padded // group_size
        w_fp16_new = w_fp16.reshape(K, NUM_GROUP, group_size)

    rmax = torch.amax(w_fp16_new.abs(), dim=-1, keepdim=True)
    qmax = 2 ** (wq_bits - 1) - 1
    qmin = -qmax

    scale_fp = rmax / qmax
    scale_fp = scale_fp.clamp(min=1e-5)

    q_tensor = torch.clamp(torch.round(w_fp16_new / scale_fp), min=qmin, max=qmax)
    w_fp16_restored = q_tensor * scale_fp

    if (group_size is None) or (group_size <= 0):
        return w_fp16_restored
    else:
        return w_fp16_restored.reshape(K, C_padded)


@torch.no_grad()
def pseudo_zero_point_quant_core(
    w_fp16, wq_bits: int = 4, group_size: Optional[int] = None
):
    """Zero-point quantization (Helper function)."""
    if (group_size is None) or (group_size <= 0):
        w_fp16_new = w_fp16
    else:
        K, C_padded = w_fp16.size()
        NUM_GROUP = C_padded // group_size
        w_fp16_new = w_fp16.reshape(K, NUM_GROUP, group_size)

    rmin = torch.amin(w_fp16_new, dim=-1, keepdim=True)
    rmax = torch.amax(w_fp16_new, dim=-1, keepdim=True)
    qmin = 0
    qmax = 2**wq_bits - 1

    range_fp = rmax - rmin
    range_fp = range_fp.clamp(min=1e-5)
    scale_fp = range_fp / (qmax - qmin)

    zero_point = torch.clamp(torch.round(-rmin / scale_fp), min=qmin, max=qmax)

    q_tensor = torch.clamp(
        torch.round(w_fp16_new / scale_fp + zero_point), min=qmin, max=qmax
    )

    w_fp16_restored = (q_tensor - zero_point) * scale_fp

    if (group_size is None) or (group_size <= 0):
        return w_fp16_restored
    else:
        return w_fp16_restored.reshape(K, C_padded)
