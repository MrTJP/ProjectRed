package mrtjp.projectred.illumination.init;

import codechicken.microblock.api.BlockMicroMaterial;
import codechicken.microblock.util.MicroMaterialRegistry;
import mrtjp.projectred.illumination.BlockLightType;
import mrtjp.projectred.illumination.part.IllumarLampMicroMaterial;
import net.neoforged.bus.api.SubscribeEvent;
import net.neoforged.neoforge.registries.RegisterEvent;

public class IlluminationMicroMaterials {

    public static void register() {
        // Cannot register deferred since MicroMaterialRegistry.MICRO_MATERIALS registry is null at this point.
        // So we register during registry event below
    }

    @SubscribeEvent
    public void onRegisterMicroMaterials(RegisterEvent event) {
        event.register(MicroMaterialRegistry.microMaterials().key(), r -> {
            for (int color = 0; color < 16; color++) {
                            int colorFinal = color;
                            // Register both variants. Microblock placement uses the block's default
                            // state, and the non-inverted lamp is unlit by default, so it needs its
                            // own material to emit light as a microblock.
                            for (boolean inverted : new boolean[]{false, true}) {
                                IllumarLampMicroMaterial material = new IllumarLampMicroMaterial(
                                        () -> BlockLightType.ILLUMAR_LAMP.getBlock(colorFinal, inverted));
                                r.register(BlockMicroMaterial.makeMaterialKey(material.state), material);
                            }
                        }
        });
    }
}
