package mrtjp.projectred.exploration.item;

import net.minecraft.core.BlockPos;
import net.minecraft.tags.BlockTags;
import net.minecraft.world.entity.EquipmentSlot;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.DiggerItem;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Tier;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.Block;
import net.minecraft.world.level.block.BonemealableBlock;
import net.minecraft.world.level.block.BushBlock;
import net.minecraft.world.level.block.GrassBlock;
import net.minecraft.world.level.block.state.BlockState;

public class SickleItem extends DiggerItem {

    private static final int RADIUS_LEAVES = 1;
    private static final int RADIUS_CROPS = 2;

    public SickleItem(Tier tier, Properties properties) {
        //TODO fix tag, or create our own sickle-able tag
        super(tier, BlockTags.REPLACEABLE, properties);
    }

    @Override
    public boolean mineBlock(ItemStack stack, Level level, BlockState state, BlockPos pos, LivingEntity entity) {
        if (entity instanceof Player player && state != null) {
            if (state.is(BlockTags.LEAVES)) {
                return runLeaves(stack, level, pos, player);
            } else if (isPlantType(state)) {
                return runCrops(stack, level, pos, player);
            }
        }
        return super.mineBlock(stack, level, state, pos, entity);
    }

    @Override
    public float getDestroySpeed(ItemStack stack, BlockState state) {
        if (state.is(BlockTags.LEAVES)) {
            return getTier().getSpeed();
        }
        return super.getDestroySpeed(stack, state);
    }

    private boolean runLeaves(ItemStack stack, Level level, BlockPos pos, Player player) {
        destroyArea(stack, level, pos, player, RADIUS_LEAVES, true);
        return true;
    }

    private boolean runCrops(ItemStack stack, Level level, BlockPos pos, Player player) {
        destroyArea(stack, level, pos, player, RADIUS_CROPS, false);
        return true;
    }

    private void destroyArea(ItemStack stack, Level level, BlockPos pos, Player player, int radius, boolean includeVertical) {
        if (level.isClientSide()) {
            return;
        }
        // The targeted block itself is removed and dropped by the game mode after
        // mineBlock returns, so only the surrounding blocks are handled here.
        int yMin = includeVertical ? -radius : 0;
        int yMax = includeVertical ? radius : 0;
        for (int x = -radius; x <= radius; x++) {
            for (int y = yMin; y <= yMax; y++) {
                for (int z = -radius; z <= radius; z++) {
                    if (x == 0 && y == 0 && z == 0) {
                        continue;
                    }
                    BlockPos p = pos.offset(x, y, z);
                    BlockState state = level.getBlockState(p);
                    boolean matches = includeVertical ? state.is(BlockTags.LEAVES) : isPlantType(state);
                    if (matches) {
                        destroyBlock(stack, level, p, state, player);
                    }
                }
            }
        }
        stack.hurtAndBreak(1, player, EquipmentSlot.MAINHAND);
    }

    private void destroyBlock(ItemStack stack, Level level, BlockPos pos, BlockState state, Player player) {
        if (state.canHarvestBlock(level, pos, player)) {
            state.getBlock().playerDestroy(level, player, pos, state, level.getBlockEntity(pos), stack);
        }
        level.removeBlock(pos, false);
    }

    private static boolean isPlantType(BlockState state) {
        Block block = state.getBlock();
        // Modern equivalents of the historical IGrowable/IPlantable plant checks.
        // Grass blocks are excluded so sickles do not harvest the dirt block itself.
        return block instanceof BonemealableBlock && !(block instanceof GrassBlock)
                || block instanceof BushBlock;
    }
}
