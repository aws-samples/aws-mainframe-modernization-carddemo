package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCopaus0cServiceRequest;
import com.client.core.dto.TargetCopaus0cServiceResponse;
import com.client.core.service.TargetCopaus0cServiceService;
import com.client.core.service.TargetCopaus0cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCopaus0cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Copaus0cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_copaus0cservice")
@Tag(name = "TargetCopaus0cServiceController", description = "REST API Controller for target_Copaus0cService")
public class TargetCopaus0cServiceController {

    private final TargetCopaus0cServiceService service;

    public TargetCopaus0cServiceController(TargetCopaus0cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCopaus0cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcopaus0cservice001")
    @Operation(summary = "Execute target_Copaus0cService Transaction Processing", description = "Endpoint invoking TargetCopaus0cServiceService#executeTargetCopaus0cservice001 (Rule BR-TARGET_COPAUS0CSERVICE-001)")
    public ResponseEntity<TargetCopaus0cServiceResponse> handleTargetCopaus0cservice001(@Valid @RequestBody(required = false) TargetCopaus0cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_copaus0cservice/targetcopaus0cservice001 invoked");
        TargetCopaus0cServiceResponse result = service.executeTargetCopaus0cservice001(request);
        return ResponseEntity.ok(result);
    }
}
